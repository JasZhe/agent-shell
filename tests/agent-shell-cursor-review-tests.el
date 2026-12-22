;;; agent-shell-cursor-review-tests.el --- Cursor review tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-cursor-review)
(require 'agent-shell)

(defun agent-shell-cursor-review-tests--params ()
  "Return a redacted permission request observed from Cursor ACP."
  '((sessionId . "session")
    (toolCall (toolCallId . "call") (kind . "execute")
              (rawInput (variant . "Bash") (command . "printf probe > /private/tmp/probe")
                        (description . "Write probe") (is_background . nil))
              (_meta (x.ai/tool (name . "run_terminal_command"))
                     (x.ai/requestingSessionId . "session")))
    (options . [((optionId . "allow-once") (kind . "allow_once"))])))

(ert-deftest agent-shell-cursor-review-extract-observed-request-test ()
  "Extract the unmodified command from the observed permission request."
  (let ((snapshot (agent-shell-cursor-review--extract
                   (agent-shell-cursor-review-tests--params) "session")))
    (should (equal (map-elt snapshot :command) "printf probe > /private/tmp/probe"))
    (should (equal (map-elt snapshot :tool-call-id) "call"))))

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

(ert-deftest agent-shell-cursor-review-permission-lifecycle-test ()
  "A normal permission prompt starts one review and ignores late results."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state
                                :buffer (current-buffer)
                                :agent-config '((:identifier . cursor))))
           (agent-shell-cursor-review-model "test-model")
           (agent-shell-cursor-review-mode nil)
           (agent-shell-cursor-review--subscription nil)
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
           (agent-shell-cursor-review-mode nil)
           (agent-shell-cursor-review--subscription nil)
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
                              (params . ,(agent-shell-cursor-review-tests--params))))
              (should (seq-find (lambda (text) (string-match-p "Needs context" text)) fragments))
              (should-not sent)
              (should-not (map-elt agent-shell--state :review-jobs)))
          (agent-shell-cursor-review-mode -1))))))

(provide 'agent-shell-cursor-review-tests)
;;; agent-shell-cursor-review-tests.el ends here
