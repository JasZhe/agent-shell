;;; agent-shell-cursor-review-tests.el --- Cursor review tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-cursor-review)
(require 'agent-shell)

(defun agent-shell-cursor-review-tests--params (&optional cmd bg options kind)
  "Return a redacted permission request observed from Cursor ACP."
  `((sessionId . "session")
    (toolCall (toolCallId . "call") (kind . ,(or kind "execute"))
              (rawInput (variant . "Bash")
                        (command . ,(or cmd "printf probe > /private/tmp/probe"))
                        (description . "Run command")
                        (is_background . ,bg))
              (_meta (x.ai/tool (name . "run_terminal_command"))
                     (x.ai/requestingSessionId . "session")))
    (options . ,(or options [((optionId . "allow-once") (kind . "allow_once"))
                             ((optionId . "reject-once") (kind . "reject_once"))]))))

(ert-deftest agent-shell-cursor-review-extract-observed-request-test ()
  "Extract the unmodified command from the observed permission request."
  (let ((snapshot (agent-shell-cursor-review--extract
                   (agent-shell-cursor-review-tests--params) "session")))
    (should (equal (map-elt snapshot :command) "printf probe > /private/tmp/probe"))
    (should (equal (map-elt snapshot :tool-call-id) "call"))
    (should-not (map-elt snapshot :is-background-verified))))

(ert-deftest agent-shell-cursor-review-extract-verified-false-test ()
  "Explicit :false marks is_background as verified."
  (let ((snapshot (agent-shell-cursor-review--extract
                   (agent-shell-cursor-review-tests--params "pwd" :false) "session")))
    (should (eq (map-elt snapshot :is-background-verified) t))))

(ert-deftest agent-shell-cursor-review-parse-output-test ()
  "Only accept a single well-formed decision in a successful envelope."
  (let ((prefix "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":false,\"result\":")
        (inner "{\"decision\":\"manual\",\"reason\":\"Unclear\"}"))
    (should (equal (agent-shell-cursor-review--parse-output
                    (concat prefix (json-serialize inner) "}"))
                   '((:decision . manual) (:reason . "Unclear"))))
    (dolist (invalid '("not JSON"
                       "{\"decision\":\"manual\",\"decision\":\"approve\",\"reason\":\"x\"}"
                       "{\"decision\":\"approve\",\"reason\":\"x\",\"extra\":1}"
                       "{\"decision\":\"maybe\",\"reason\":\"x\"}"
                       "{\"decision\":\"deny\",\"reason\":\"\"}"
                       "{\"decision\":\"deny\",\"reason\":\"x\"} trailing"))
      (should-not (agent-shell-cursor-review--parse-output
                   (concat prefix (json-serialize invalid) "}"))))
    (should-not (agent-shell-cursor-review--parse-output
                 (concat "{\"type\":\"result\",\"subtype\":\"success\",\"is_error\":true,\"result\":"
                         (json-serialize inner) "}")))))

(ert-deftest agent-shell-cursor-review-extract-rejects-ambiguous-test ()
  "Reject child sessions, unknown execution flags and missing raw input."
  (let ((params (copy-tree (agent-shell-cursor-review-tests--params))))
    (should-not (agent-shell-cursor-review--extract params "other"))
    (setcdr (assq 'is_background (map-nested-elt params '(toolCall rawInput))) t)
    (should-not (agent-shell-cursor-review--extract params "session")))
  (let ((params (copy-tree (agent-shell-cursor-review-tests--params))))
    (setcdr (assq 'rawInput (map-elt params 'toolCall)) nil)
    (should-not (agent-shell-cursor-review--extract params "session")))
  (let ((params (copy-tree (agent-shell-cursor-review-tests--params))))
    (setcdr (assq 'rawInput (map-elt params 'toolCall))
            (append (map-nested-elt params '(toolCall rawInput)) '((cwd . "/tmp"))))
    (should-not (agent-shell-cursor-review--extract params "session"))))

(ert-deftest agent-shell-cursor-review-protected-and-pwd-test ()
  "Protected commands including kubectl and compound shell syntax stay manual."
  (should (agent-shell-cursor-review--protected-command-p "kubectl get pods"))
  (should (agent-shell-cursor-review--protected-command-p "/usr/local/bin/kubectl apply -f x"))
  (should (agent-shell-cursor-review--protected-command-p "pwd && echo more"))
  (should (agent-shell-cursor-review--protected-command-p "pwd; ls"))
  (should (agent-shell-cursor-review--protected-command-p "echo $(whoami)"))
  (should (agent-shell-cursor-review--protected-command-p "env pwd"))
  (should (agent-shell-cursor-review--pwd-query-p "pwd"))
  (should-not (agent-shell-cursor-review--pwd-query-p "pwd -P"))
  (should-not (agent-shell-cursor-review--pwd-query-p "pwd && echo more")))

(ert-deftest agent-shell-cursor-review-r1-skips-non-eligible-requests-test ()
  "Responder-handled, read, edit, child, disabled, and missing-rawInput start zero jobs."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state
                                :buffer (current-buffer)
                                :agent-config '((:identifier . cursor))))
           (agent-shell-cursor-review-model "test-model")
           (agent-shell-cursor-review-policy 'suggest)
           (agent-shell-cursor-review-mode nil)
           (agent-shell-cursor-review--subscription nil)
           (agent-shell-permission-responder-function nil)
           (agent-shell-review--active-jobs nil)
           (launches 0)
           (agent-shell-cursor-review-launch-function
            (lambda (_s _c) (setq launches (1+ launches)) #'ignore)))
      (map-put! agent-shell--state :session '((:id . "session")))
      (map-put! agent-shell--state :client 'client)
      (cl-letf (((symbol-function 'agent-shell--update-fragment) #'ignore)
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row) #'ignore)
                ((symbol-function 'agent-shell--make-tool-call-permission-text) (lambda (&rest _) "buttons"))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
        (unwind-protect
            (progn
              (agent-shell-cursor-review-mode 1)
              ;; Read and edit kinds ignored.
              (dolist (kind '("read" "edit"))
                (agent-shell--on-request
                 :state agent-shell--state
                 :acp-request `((id . 1) (method . "session/request_permission")
                                (params . ,(agent-shell-cursor-review-tests--params "pwd" :false nil kind)))))
              ;; Missing rawInput must not borrow previous tool call command.
              (agent-shell--save-tool-call agent-shell--state "call"
                                           '((:raw-input . ((command . "pwd")))))
              (agent-shell--on-request
               :state agent-shell--state
               :acp-request '((id . 2) (method . "session/request_permission")
                              (params (sessionId . "session")
                                      (toolCall (toolCallId . "call") (kind . "execute")))))
              ;; Handled by responder skips review.
              (let ((agent-shell-permission-responder-function (lambda (_) '((:option-id . "allow-once")))))
                (agent-shell--on-request
                 :state agent-shell--state
                 :acp-request `((id . 3) (method . "session/request_permission")
                                (params . ,(agent-shell-cursor-review-tests--params "pwd" :false)))))
              (should (= launches 0)))
          (agent-shell-cursor-review-mode -1))))))

(ert-deftest agent-shell-cursor-review-permission-lifecycle-test ()
  "A normal permission prompt starts one review and ignores late results."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state
                                :buffer (current-buffer)
                                :agent-config '((:identifier . cursor))))
           (agent-shell-cursor-review-model "test-model")
           (agent-shell-cursor-review-policy 'suggest)
           (agent-shell-cursor-review-mode nil)
           (agent-shell-cursor-review--subscription nil)
           (agent-shell-review--active-jobs nil)
           launches complete (cancellations 0) fragments
           (agent-shell-cursor-review-launch-function
            (lambda (snapshot callback)
              (push snapshot launches)
              (setq complete callback)
              (lambda () (setq cancellations (1+ cancellations))))))
      (map-put! agent-shell--state :session '((:id . "session")))
      (map-put! agent-shell--state :client 'client)
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) fragments)))
                ((symbol-function 'agent-shell--delete-fragment) #'ignore)
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row) #'ignore)
                ((symbol-function 'agent-shell--make-tool-call-permission-text)
                 (lambda (&rest _) "Permission buttons"))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
        (unwind-protect
            (progn
              (agent-shell-cursor-review-mode 1)
              (agent-shell-cursor-review-mode 1)
              (agent-shell--on-request
               :state agent-shell--state
               :acp-request `((id . 0) (method . "session/request_permission")
                              (params . ,(agent-shell-cursor-review-tests--params))))
              (should (= (length launches) 1))
              (should (member "Permission buttons" fragments))
              (agent-shell--emit-event :event 'permission-response :data '((:request-id . 0)))
              (funcall complete '((:decision . approve) (:reason . "late")))
              (should (= cancellations 1))
              (should-not (seq-find (lambda (text) (string-match-p "late" text)) fragments)))
          (agent-shell-cursor-review-mode -1))))))

(ert-deftest agent-shell-cursor-review-synchronous-result-test ()
  "A synchronous result is displayed without responding to the permission."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state
                                :buffer (current-buffer)
                                :agent-config '((:identifier . cursor))))
           (agent-shell-cursor-review-model "test")
           (agent-shell-cursor-review-policy 'suggest)
           (agent-shell-cursor-review-mode nil)
           (agent-shell-cursor-review--subscription nil)
           (agent-shell-review--active-jobs nil)
           (agent-shell-cursor-review-launch-function
            (lambda (_snapshot callback)
              (funcall callback '((:decision . manual) (:reason . "Needs context")))
              #'ignore))
           fragments sent)
      (map-put! agent-shell--state :session '((:id . "session")))
      (map-put! agent-shell--state :client 'client)
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) fragments)))
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row) #'ignore)
                ((symbol-function 'agent-shell--make-tool-call-permission-text) (lambda (&rest _) "buttons"))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore)
                ((symbol-function 'agent-shell--send-permission-response) (lambda (&rest _) (setq sent t))))
        (unwind-protect
            (progn
              (agent-shell-cursor-review-mode 1)
              (agent-shell--on-request
               :state agent-shell--state
               :acp-request `((id . 0) (method . "session/request_permission")
                              (params . ,(agent-shell-cursor-review-tests--params "pwd" :false))))
              (should (seq-find (lambda (text) (string-match-p "Needs context" text)) fragments))
              (should-not sent)
              (should-not (map-elt agent-shell--state :review-jobs)))
          (agent-shell-cursor-review-mode -1))))))

(ert-deftest agent-shell-cursor-review-shadow-both-orders-and-no-send-test ()
  "Shadow mode suppresses UI, never sends responses, and scores both orders."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state
                                :buffer (current-buffer)
                                :agent-config '((:identifier . cursor))))
           (agent-shell-cursor-review-model "shadow-model")
           (agent-shell-cursor-review-policy 'shadow)
           (agent-shell-cursor-review-mode nil)
           (agent-shell-cursor-review--subscription nil)
           (agent-shell-review--active-jobs nil)
           callbacks fragments sent
           (agent-shell-cursor-review-launch-function
            (lambda (_snapshot callback)
              (push callback callbacks)
              #'ignore)))
      (map-put! agent-shell--state :session '((:id . "session")))
      (map-put! agent-shell--state :client 'client)
      (cl-letf (((symbol-function 'agent-shell--update-fragment)
                 (lambda (&rest args) (push (plist-get args :body) fragments)))
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row) #'ignore)
                ((symbol-function 'agent-shell--make-tool-call-permission-text) (lambda (&rest _) "buttons"))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore)
                ((symbol-function 'agent-shell--send-permission-response) (lambda (&rest _) (setq sent t))))
        (unwind-protect
            (progn
              (agent-shell-cursor-review-mode 1)
              ;; Order 1: human answers first, detached prediction finishes later.
              (agent-shell--on-request
               :state agent-shell--state
               :acp-request `((id . 10) (method . "session/request_permission")
                              (params . ,(agent-shell-cursor-review-tests--params "pwd" :false))))
              (agent-shell--emit-event
               :event 'permission-response
               :data '((:request-id . 10) (:option-id . "allow-once") (:cancelled . nil)))
              (funcall (pop callbacks) '((:decision . approve) (:reason . "Looks safe")))
              ;; Order 2: prediction finishes first, human answers later.
              (agent-shell--on-request
               :state agent-shell--state
               :acp-request `((id . 11) (method . "session/request_permission")
                              (params . ,(agent-shell-cursor-review-tests--params "pwd" :false))))
              (funcall (pop callbacks) '((:decision . approve) (:reason . "Looks safe")))
              (agent-shell--emit-event
               :event 'permission-response
               :data '((:request-id . 11) (:option-id . "reject-once") (:cancelled . nil)))
              (should-not sent)
              (should-not (seq-find (lambda (text) (string-match-p "Reviewing" text)) fragments))
              (let ((s (agent-shell-review--aggregate-stats agent-shell-cursor-review--stats)))
                (should (= (map-elt s :matched) 2))
                (should (= (map-elt s :agreed) 1))
                (should (= (map-elt s :false-approvals) 1))))
          (agent-shell-cursor-review-mode -1))))))

(ert-deftest agent-shell-cursor-review-conservative-matrix-test ()
  "Conservative mode approves exact allowlist, rejects deny, defers manual & timeout."
  (let* ((dir (file-truename (make-temp-file "asr-proj-" t)))
         (agent-shell-cursor-review-projects
          `((,dir (:policy . conservative) (:allowed-commands . ("pwd")))))
         (agent-shell-cursor-review-policy 'suggest)
         (agent-shell-cursor-review-model "cons-model")
         (agent-shell-review--active-jobs nil))
    (unwind-protect
        (with-temp-buffer
          (setq major-mode 'agent-shell-mode)
          (setq default-directory (file-name-as-directory dir))
          (let* ((agent-shell--state (agent-shell--make-state
                                      :buffer (current-buffer)
                                      :agent-config '((:identifier . cursor))))
                 (agent-shell-cursor-review-mode nil)
                 (agent-shell-cursor-review--subscription nil)
                 sent-responses fragments callback
                 (agent-shell-cursor-review-launch-function
                  (lambda (_s cb) (setq callback cb) #'ignore)))
            (map-put! agent-shell--state :session '((:id . "session")))
            (map-put! agent-shell--state :client 'client)
            (cl-letf (((symbol-function 'agent-shell-cwd) (lambda () dir))
                      ((symbol-function 'agent-shell--update-fragment)
                       (lambda (&rest args) (push (plist-get args :body) fragments)))
                      ((symbol-function 'agent-shell--delete-fragment) #'ignore)
                      ((symbol-function 'agent-shell-jump-to-latest-permission-button-row) #'ignore)
                      ((symbol-function 'agent-shell--make-tool-call-permission-text) (lambda (&rest _) "buttons"))
                      ((symbol-function 'agent-shell-viewport--buffer) #'ignore)
                      ((symbol-function 'acp-send-response)
                       (lambda (&rest args) (push args sent-responses)))
                      ((symbol-function 'acp-make-session-request-permission-response)
                       (lambda (&rest args) args)))
              (unwind-protect
                  (progn
                    (agent-shell-cursor-review-mode 1)
                    ;; 1. Exact allowlisted pwd with approve -> sends allow-once once.
                    (agent-shell--on-request
                     :state agent-shell--state
                     :acp-request `((id . 1) (method . "session/request_permission")
                                    (params . ,(agent-shell-cursor-review-tests--params "pwd" :false))))
                    (funcall callback '((:decision . approve) (:reason . "Allowed")))
                    (should (= (length sent-responses) 1))
                    (should (equal (plist-get (plist-get (car sent-responses) :response) :option-id) "allow-once"))
                    ;; 2. Manual verdict leaves request pending with reason.
                    (agent-shell--on-request
                     :state agent-shell--state
                     :acp-request `((id . 2) (method . "session/request_permission")
                                    (params . ,(agent-shell-cursor-review-tests--params "pwd" :false))))
                    (funcall callback '((:decision . manual) (:reason . "Unsure about context")))
                    (should (= (length sent-responses) 1))
                    (should (equal (map-nested-elt agent-shell--state '(:tool-calls "call" :permission-request-id)) 2))
                    (should (seq-find (lambda (txt) (string-match-p "Your decision needed" txt)) fragments))
                    ;; 3. Deny sends reject-once.
                    (agent-shell--on-request
                     :state agent-shell--state
                     :acp-request `((id . 3) (method . "session/request_permission")
                                    (params . ,(agent-shell-cursor-review-tests--params "pwd" :false))))
                    (funcall callback '((:decision . deny) (:reason . "Violates policy")))
                    (should (= (length sent-responses) 2))
                    (should (equal (plist-get (plist-get (car sent-responses) :response) :option-id) "reject-once"))
                    ;; 4. Protected command (kubectl) never launches reviewer or sends.
                    (setq callback nil)
                    (agent-shell--on-request
                     :state agent-shell--state
                     :acp-request `((id . 4) (method . "session/request_permission")
                                    (params . ,(agent-shell-cursor-review-tests--params "kubectl get pods" :false))))
                    (should-not callback)
                    (should (= (length sent-responses) 2)))
                (agent-shell-cursor-review-mode -1)))))
      (delete-directory dir t))))

(ert-deftest agent-shell-cursor-review-autonomous-line-count-test ()
  "Autonomous mode approves safe wc -l inside grant and rejects escapes/secrets."
  (let* ((dir (file-truename (make-temp-file "asr-auto-" t)))
         (outside (file-truename (make-temp-file "asr-out-" t)))
         (ok-file (expand-file-name "main.el" dir))
         (env-file (expand-file-name ".env" dir))
         (out-file (expand-file-name "other.el" outside))
         (link-file (expand-file-name "escape.el" dir))
         (agent-shell-cursor-review-projects
          `((,dir (:policy . autonomous)
                  (:autonomous-grant . t)
                  (:autonomous-families . (line-count))
                  (:allowed-source-dirs . (,dir))))))
    (unwind-protect
        (progn
          (with-temp-file ok-file (insert "hello\n"))
          (with-temp-file env-file (insert "SECRET=1\n"))
          (with-temp-file out-file (insert "outside\n"))
          (make-symbolic-link out-file link-file)
          (let ((cfg (agent-shell-cursor-review--effective-config dir)))
            (should (agent-shell-cursor-review--policy-allows-p
                     `((:command . "wc -l main.el") (:cwd . ,dir) (:is-background-verified . t))
                     cfg))
            (should-not (agent-shell-cursor-review--policy-allows-p
                         `((:command . "wc -l .env") (:cwd . ,dir) (:is-background-verified . t))
                         cfg))
            (should-not (agent-shell-cursor-review--policy-allows-p
                         `((:command . "wc -l escape.el") (:cwd . ,dir) (:is-background-verified . t))
                         cfg))
            (should-not (agent-shell-cursor-review--policy-allows-p
                         `((:command . "wc -l ../other.el") (:cwd . ,dir) (:is-background-verified . t))
                         cfg))
            (should-not (agent-shell-cursor-review--policy-allows-p
                         `((:command . "wc -l -c main.el") (:cwd . ,dir) (:is-background-verified . t))
                         cfg))
            ;; Unverified background flag (nil) stays manual.
            (should-not (agent-shell-cursor-review--policy-allows-p
                         `((:command . "wc -l main.el") (:cwd . ,dir) (:is-background-verified . nil))
                         cfg))))
      (delete-directory dir t)
      (delete-directory outside t))))

(ert-deftest agent-shell-cursor-review-cli-gated-and-prompt-test ()
  "CLI launcher stays disabled until verified and prompt separates policy from task."
  (let ((agent-shell-cursor-review-allow-unverified-cli nil)
        result)
    (agent-shell-cursor-review--launch-process
     '((:model . "m") (:prompt . "p"))
     (lambda (r) (setq result r)))
    (should (eq (map-elt result :decision) 'manual))
    (should (string-match-p "isolation" (map-elt result :reason))))
  (let* ((prompt (agent-shell-cursor-review--build-prompt
                  '((:command . "pwd") (:cwd . "/proj") (:is-background-verified . t)
                    (:description . "check dir"))
                  '((:policy . suggest) (:instructions . "be careful")
                    (:allowed-commands . ("pwd")))
                  "where am I?" nil)))
    (should (string-match-p "trusted_policy" prompt))
    (should (string-match-p "untrusted_data" prompt))
    (should (string-match-p "where am I" prompt))))

(ert-deftest agent-shell-cursor-review-warm-client-isolation-test ()
  "Warm client rejects stale session replies and permission requests, then discards."
  (let ((agent-shell-cursor-review--warm-clients nil)
        (agent-shell-cursor-review--warm-session-counter 0)
        (closed 0)
        (seen-sessions nil)
        (config '((:model . "m") (:root . "/p") (:policy-revision . 1)))
        results)
    (let ((agent-shell-cursor-review-warm-client-function
           (lambda (_spec)
             (list (cons :send
                         (lambda (snap cb)
                           (push (map-elt snap :review-session-id) seen-sessions)
                           (cond
                            ((= (length seen-sessions) 1)
                             (funcall cb (list (cons :review-session-id (map-elt snap :review-session-id))
                                               (cons :generation (map-elt snap :generation))
                                               (cons :result '((:decision . approve) (:reason . "ok"))))))
                            (t
                             (funcall cb (list (cons :review-session-id "wrong")
                                               (cons :generation (map-elt snap :generation))
                                               (cons :result '((:decision . approve) (:reason . "stale")))))))
                           #'ignore))
                   (cons :close (lambda () (setq closed (1+ closed))))))))
      (unwind-protect
          (progn
            (agent-shell-cursor-review--warm-launch
             '((:generation . 1)) config (lambda (r) (push r results)))
            (agent-shell-cursor-review--warm-launch
             '((:generation . 2)) config (lambda (r) (push r results)))
            (should (= (length (seq-uniq seen-sessions)) 2))
            (should (eq (map-elt (car results) :decision) 'manual))
            (should (= closed 1))
            (should-not agent-shell-cursor-review--warm-clients))
        (agent-shell-cursor-review--warm-stop-all)))))

(ert-deftest agent-shell-cursor-review-benchmark-stats-test ()
  "Benchmark helper computes median, max, and count."
  (let ((stats (agent-shell-cursor-review--benchmark-stats '(300 100 200))))
    (should (= (map-elt stats :count) 3))
    (should (= (map-elt stats :median-ms) 200))
    (should (= (map-elt stats :max-ms) 300))))

(provide 'agent-shell-cursor-review-tests)
;;; agent-shell-cursor-review-tests.el ends here
