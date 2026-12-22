;;; agent-shell-peers-tests.el --- Peer routing tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-peers)

(ert-deftest agent-shell-peers-literal-prompt-test ()
  "Peer prompts bypass file mention expansion exactly once."
  (with-temp-buffer
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (agent-shell-show-busy-indicator nil)
           (agent-shell--transcript-file nil)
           (prompt "Peer says @secret.txt")
           captured)
      (map-put! agent-shell--state :session '((:id . "session") (:title . "Title")))
      (map-put! agent-shell--state :peer-literal-prompt prompt)
      (cl-letf (((symbol-function 'agent-shell--state) (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--send-request)
                 (lambda (&rest args) (setq captured (plist-get args :request))))
                ((symbol-function 'agent-shell--prompt-content-blocks)
                 (lambda (_) (error "Unexpected attachment expansion")))
                ((symbol-function 'agent-shell--expand-truncated-regions)
                 (lambda (_) (error "Unexpected expansion")))
                ((symbol-function 'agent-shell--append-transcript) #'ignore)
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
        (agent-shell--send-command :prompt prompt :shell-buffer (current-buffer))
        (should (equal (map-nested-elt captured '(:params prompt))
                       `[((type . "text") (text . ,prompt))]))
        (should-not (map-elt agent-shell--state :peer-literal-prompt))))))

(ert-deftest agent-shell-peers-literal-mismatch-test ()
  "A changed reserved prompt fails before any request is sent."
  (with-temp-buffer
    (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer))) sent)
      (map-put! agent-shell--state :peer-literal-prompt "expected")
      (cl-letf (((symbol-function 'agent-shell--send-request) (lambda (&rest _) (setq sent t))))
        (should-error (agent-shell--send-command :prompt "different" :shell-buffer (current-buffer)))
        (should-not sent)
        (should-not (map-elt agent-shell--state :peer-literal-prompt))))))

(ert-deftest agent-shell-peers-close-removes-queued-messages-test ()
  "Closing an exchange removes its pending messages without touching others."
  (let* ((exchange (list (cons :id "q1") (cons :timer nil)))
         (other (list (cons :id "q2")))
         (peer (list (cons :queue (list (list (cons :exchange exchange))
                                       (list (cons :exchange other))))))
         (agent-shell-peers--registrations (list peer))
         (agent-shell-peers--exchanges (list exchange other)))
    (agent-shell-peers--close exchange)
    (should (equal agent-shell-peers--exchanges (list other)))
    (should (equal (map-elt peer :queue) (list (list (cons :exchange other)))))))

(ert-deftest agent-shell-peers-manual-question-and-reply-test ()
  "Two registered sessions route a question and its reply once."
  (let ((agent-shell-peers--registrations nil)
        (agent-shell-peers--exchanges nil)
        (agent-shell-peers--history nil)
        (agent-shell-peers--counter 0)
        (first (generate-new-buffer " *peer-first*"))
        (second (generate-new-buffer " *peer-second*"))
        deliveries)
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-peers--ready-p)
                   (lambda (peer) (agent-shell-peers--live-p peer)))
                  ((symbol-function 'agent-shell-insert)
                   (lambda (&rest args)
                     (push (list (current-buffer) (plist-get args :text)) deliveries)
                     (map-put! agent-shell--state :peer-literal-prompt nil)
                     t)))
          (dolist (buffer (list first second))
            (with-current-buffer buffer
              (setq major-mode 'agent-shell-mode)
              (setq-local agent-shell--state (agent-shell--make-state :buffer buffer))
              (map-put! agent-shell--state :client buffer)
              (map-put! agent-shell--state :init-finished t)
              (map-put! agent-shell--state :session `((:id . ,(buffer-name buffer))))))
          (with-current-buffer first (agent-shell-peers-register "first"))
          (with-current-buffer second (agent-shell-peers-register "second"))
          (with-current-buffer first
            (agent-shell-peers-notify "second" "Status")
            (agent-shell-peers-ask "second" "Check @file"))
          (let ((exchange (car agent-shell-peers--exchanges)))
            (agent-shell-peers--drain (with-current-buffer second
                                        (map-elt agent-shell--state :peer-registration)))
            (should (eq (map-elt exchange :phase) 'queued))
            (with-current-buffer second
              (agent-shell-peers--event (map-elt agent-shell--state :peer-registration)
                                        '((:event . turn-complete))))
            (agent-shell-peers--drain (with-current-buffer second
                                        (map-elt agent-shell--state :peer-registration)))
            (should (eq (map-elt exchange :phase) 'delivered))
            (with-current-buffer second (agent-shell-peers-reply (map-elt exchange :id) "Looks good"))
            (agent-shell-peers--drain (with-current-buffer first
                                        (map-elt agent-shell--state :peer-registration)))
            (should (= (length deliveries) 3))
            (should-not agent-shell-peers--exchanges)))
      (dolist (buffer (list first second))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (agent-shell-peers-unregister))
          (kill-buffer buffer))))))

(ert-deftest agent-shell-peers-permission-remains-manual-test ()
  "Peer turns bypass automatic permission responders and show the prompt."
  (with-temp-buffer
    (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
          (agent-shell-permission-responder-function (lambda (_) (error "Unexpected responder")))
          shown)
      (map-put! agent-shell--state :peer-turn 'peer)
      (cl-letf (((symbol-function 'agent-shell--state) (lambda () agent-shell--state))
                ((symbol-function 'agent-shell--update-fragment) (lambda (&rest _) (setq shown t)))
                ((symbol-function 'agent-shell-jump-to-latest-permission-button-row) #'ignore)
                ((symbol-function 'agent-shell--make-tool-call-permission-text) (lambda (&rest _) "permission"))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
        (agent-shell--on-request
         :state agent-shell--state
         :acp-request '((id . 0) (method . "session/request_permission")
                        (params (toolCall (toolCallId . "tool") (kind . "execute")))))
        (should shown)
        (should (equal (map-nested-elt agent-shell--state '(:tool-calls "tool" :permission-request-id)) 0))))))

(ert-deftest agent-shell-peers-draft-blocks-delivery-test ()
  "A draft, including whitespace, blocks automatic delivery."
  (with-temp-buffer
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (peer `((:buffer . ,(current-buffer)) (:client . client) (:session-id . "session"))))
      (setq major-mode 'agent-shell-mode)
      (map-put! agent-shell--state :client 'client)
      (map-put! agent-shell--state :session '((:id . "session")))
      (map-put! agent-shell--state :init-finished t)
      (map-put! agent-shell--state :peer-registration peer)
      (insert " ")
      (cl-letf (((symbol-function 'agent-shell--prompt-input-start) (lambda () (point-min)))
                ((symbol-function 'shell-maker-busy) (lambda () nil))
                ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
        (should-not (agent-shell-peers--ready-p peer))
        (erase-buffer)
        (should (agent-shell-peers--ready-p peer))))))

(ert-deftest agent-shell-peers-uncertain-submit-keeps-peer-turn-test ()
  "A submission error after consumption retains peer-turn protection."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (peer (list (cons :buffer (current-buffer)) (cons :client 'client)
                       (cons :session-id "s") (cons :queue nil)))
           (exchange (list (cons :sender peer) (cons :recipient peer)
                           (cons :deadline (+ (float-time) 60)) (cons :timer nil)))
           (agent-shell-peers--registrations (list peer))
           (agent-shell-peers--exchanges (list exchange)))
      (map-put! agent-shell--state :client 'client)
      (map-put! agent-shell--state :session '((:id . "s")))
      (map-put! agent-shell--state :peer-registration peer)
      (map-put! peer :queue (list (list (cons :exchange exchange)
                                       (cons :prompt "message") (cons :phase 'delivered))))
      (cl-letf (((symbol-function 'agent-shell-peers--ready-p) (lambda (_) t))
                ((symbol-function 'agent-shell-insert)
                 (lambda (&rest _)
                   (map-put! agent-shell--state :peer-literal-prompt nil)
                   (error "Uncertain send"))))
        (agent-shell-peers--drain peer)
        (should (eq (map-elt agent-shell--state :peer-turn) exchange))
        (should-not agent-shell-peers--exchanges)))))

(ert-deftest agent-shell-peers-finished-without-reply-test ()
  "A tool-capable peer that does not reply sends a single terminal status."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (agent-shell-peers-mcp--endpoint '((:connected . t)))
           (peer (list (cons :alias "reviewer") (cons :buffer (current-buffer))))
           (sender (list (cons :alias "builder") (cons :queue nil)))
           (exchange `((:id . "q1") (:sender . ,sender) (:recipient . ,peer)
                       (:expected-speaker . ,peer) (:mode . ask)
                       (:phase . delivered)))
           (agent-shell-peers--registrations (list peer sender))
           (agent-shell-peers--exchanges (list exchange)))
      (map-put! agent-shell--state :peer-turn exchange)
      (agent-shell-peers--event peer '((:event . turn-complete)))
      (should (eq (map-elt exchange :phase) 'reply-queued))
      (should (= (length (map-elt sender :queue)) 1))
      (should-not (map-elt agent-shell--state :peer-turn))
      (agent-shell-peers--event peer '((:event . turn-complete)))
      (should (= (length (map-elt sender :queue)) 1)))))

(ert-deftest agent-shell-peers-discuss-round-caps-test ()
  "Bounded discussions stop at exactly 6 deliveries (cap 3) and 2 (cap 1)."
  (dolist (spec '((3 . 6) (1 . 2)))
    (let* ((cap (car spec))
           (expected (cdr spec))
           (agent-shell-peers-discuss-max-rounds cap)
           (agent-shell-peers--registrations nil)
           (agent-shell-peers--exchanges nil)
           (agent-shell-peers--history nil)
           (agent-shell-peers--counter 0)
           (buf-a (generate-new-buffer " *disc-a*"))
           (buf-b (generate-new-buffer " *disc-b*"))
           (deliveries 0))
      (unwind-protect
          (cl-letf (((symbol-function 'agent-shell-peers--ready-p)
                     (lambda (peer) (agent-shell-peers--live-p peer)))
                    ((symbol-function 'agent-shell-insert)
                     (lambda (&rest _)
                       (setq deliveries (1+ deliveries))
                       (map-put! agent-shell--state :peer-literal-prompt nil)
                       t)))
            (dolist (b (list buf-a buf-b))
              (with-current-buffer b
                (setq major-mode 'agent-shell-mode)
                (setq-local agent-shell--state (agent-shell--make-state :buffer b))
                (map-put! agent-shell--state :client b)
                (map-put! agent-shell--state :init-finished t)
                (map-put! agent-shell--state :session `((:id . ,(buffer-name b))))))
            (with-current-buffer buf-a (agent-shell-peers-register "a"))
            (with-current-buffer buf-b (agent-shell-peers-register "b"))
            (let* ((peer-a (with-current-buffer buf-a (map-elt agent-shell--state :peer-registration)))
                   (peer-b (with-current-buffer buf-b (map-elt agent-shell--state :peer-registration)))
                   (id (with-current-buffer buf-a (agent-shell-peers-ask "b" "Discuss" "discuss"))))
              (while agent-shell-peers--exchanges
                (let ((ex (car agent-shell-peers--exchanges)))
                  (agent-shell-peers--drain peer-a)
                  (agent-shell-peers--drain peer-b)
                  (when (memq ex agent-shell-peers--exchanges)
                    (let ((speaker (map-elt ex :expected-speaker)))
                      (with-current-buffer (map-elt speaker :buffer)
                        (agent-shell-peers-reply id "next" t (map-elt ex :step)))
                      (with-current-buffer (map-elt speaker :buffer)
                        (map-put! agent-shell--state :peer-turn nil))))))
              (should (= deliveries expected))))
        (dolist (b (list buf-a buf-b))
          (when (buffer-live-p b)
            (with-current-buffer b (agent-shell-peers-unregister))
            (kill-buffer b)))))))

(ert-deftest agent-shell-peers-groups-and-revocation-test ()
  "Cross-project groups allow members, block outsiders, and revoke on config change."
  (let* ((dir-a (file-truename (make-temp-file "pg-a-" t)))
         (dir-b (file-truename (make-temp-file "pg-b-" t)))
         (dir-c (file-truename (make-temp-file "pg-c-" t)))
         (agent-shell-peers-groups
          `(("team" ("front" . ,dir-a) ("back" . ,dir-b))))
         (agent-shell-peers--registrations nil)
         (agent-shell-peers--exchanges nil)
         (agent-shell-peers--counter 0)
         (buf-a (generate-new-buffer " *pg-a*"))
         (buf-b (generate-new-buffer " *pg-b*"))
         (buf-c (generate-new-buffer " *pg-c*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-insert) #'ignore))
          (dolist (spec `((,buf-a ,dir-a) (,buf-b ,dir-b) (,buf-c ,dir-c)))
            (with-current-buffer (car spec)
              (setq major-mode 'agent-shell-mode)
              (setq default-directory (file-name-as-directory (cadr spec)))
              (setq-local agent-shell--state (agent-shell--make-state :buffer (car spec)))
              (map-put! agent-shell--state :client (car spec))
              (map-put! agent-shell--state :init-finished t)
              (map-put! agent-shell--state :session `((:id . ,(buffer-name (car spec)))))))
          (with-current-buffer buf-a (agent-shell-peers-register "front" "team"))
          (with-current-buffer buf-b (agent-shell-peers-register "back" "team"))
          ;; Outsider cannot enroll in team.
          (with-current-buffer buf-c
            (should-error (agent-shell-peers-register "intruder" "team")))
          ;; Members can queue messages across projects.
          (with-current-buffer buf-a
            (should (agent-shell-peers-ask "back" "API contract?")))
          (should (= (length agent-shell-peers--exchanges) 1))
          ;; Removing member from config revokes queued exchange.
          (setq agent-shell-peers-groups `(("team" ("front" . ,dir-a))))
          (agent-shell-peers-revoke-stale-groups)
          (should-not agent-shell-peers--exchanges))
      (dolist (b (list buf-a buf-b buf-c))
        (when (buffer-live-p b)
          (with-current-buffer b (agent-shell-peers-unregister))
          (kill-buffer b)))
      (dolist (d (list dir-a dir-b dir-c))
        (delete-directory d t)))))

(ert-deftest agent-shell-peers-attachments-validation-test ()
  "Attachments validate paths, symlink escapes, OIDs, limits, and one-use handles."
  (let* ((root (file-truename (make-temp-file "pa-root-" t)))
         (outside (file-truename (make-temp-file "pa-out-" t)))
         (out-file (expand-file-name "secret.txt" outside))
         (link (expand-file-name "esc.txt" root))
         (agent-shell-peers--attachment-handles nil)
         (sender (list (cons :alias "s") (cons :root root)
                       (cons :scope (agent-shell-peers--make-scope 'project root))))
         (recipient (list (cons :alias "r") (cons :root root)
                          (cons :scope (agent-shell-peers--make-scope 'project root)))))
    (unwind-protect
        (progn
          (with-temp-file out-file (insert "secret"))
          (make-symbolic-link out-file link)
          ;; Valid file_ref passes.
          (should (agent-shell-peers--validate-attachments
                   sender recipient
                   '(((type . "file_ref") (path . "src/a.el") (start_line . 1) (end_line . 5)))))
          ;; Traversal, absolute, symlink escape, reversed range rejected.
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         '(((type . "file_ref") (path . "../x") (start_line . 1) (end_line . 2)))))
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         '(((type . "file_ref") (path . "/etc/passwd") (start_line . 1) (end_line . 2)))))
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         '(((type . "file_ref") (path . "esc.txt") (start_line . 1) (end_line . 2)))))
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         '(((type . "file_ref") (path . "a.el") (start_line . 5) (end_line . 2)))))
          ;; Valid commit passes, short SHA fails.
          (should (agent-shell-peers--validate-attachments
                   sender recipient
                   `(((type . "commit") (object_id . ,(make-string 40 ?a))))))
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         '(((type . "commit") (object_id . "abc123")))))
          ;; One-use handle works once then fails.
          (push (cons "att-1"
                      (list (cons :id "att-1") (cons :sender sender) (cons :recipient recipient)
                            (cons :scope (agent-shell-peers--peer-scope sender))
                            (cons :type "excerpt") (cons :content "only this")
                            (cons :bytes 9) (cons :deadline (+ (float-time) 60))))
                agent-shell-peers--attachment-handles)
          (let ((resolved (agent-shell-peers--validate-attachments
                           sender recipient
                           '(((type . "excerpt") (handle . "att-1"))))))
            (should (equal (map-elt (car resolved) 'content) "only this")))
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         '(((type . "excerpt") (handle . "att-1")))))
          ;; Combined byte limit enforced.
          (should-error (agent-shell-peers--validate-attachments
                         sender recipient
                         `(((type . "code") (content . ,(make-string 17000 ?x)))))))
      (delete-directory root t)
      (delete-directory outside t))))

(ert-deftest agent-shell-peers-child-buffer-rejected-test ()
  "Non-agent-shell and subagent output buffers cannot register as peers."
  (with-temp-buffer
    (special-mode)
    (should (agent-shell-peers--child-buffer-p (current-buffer)))
    (should-error (agent-shell-peers-register "child"))))

(provide 'agent-shell-peers-tests)
;;; agent-shell-peers-tests.el ends here
