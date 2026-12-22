;;; agent-shell-cursor-review-tests.el --- Cursor review tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-cursor-review)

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

(provide 'agent-shell-cursor-review-tests)
;;; agent-shell-cursor-review-tests.el ends here
