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
          (with-current-buffer first (agent-shell-peers-ask "second" "Check @file"))
          (let ((exchange (car agent-shell-peers--exchanges)))
            (agent-shell-peers--drain (with-current-buffer second
                                        (map-elt agent-shell--state :peer-registration)))
            (should (eq (map-elt exchange :phase) 'delivered))
            (with-current-buffer second (agent-shell-peers-reply (map-elt exchange :id) "Looks good"))
            (agent-shell-peers--drain (with-current-buffer first
                                        (map-elt agent-shell--state :peer-registration)))
            (should (= (length deliveries) 2))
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

(provide 'agent-shell-peers-tests)
;;; agent-shell-peers-tests.el ends here
