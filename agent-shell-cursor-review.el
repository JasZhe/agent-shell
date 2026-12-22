;;; agent-shell-cursor-review.el --- Cursor permission review -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Extract commands from Cursor's ACP permission requests.

;;; Code:

(require 'agent-shell-review)
(require 'map)
(require 'seq)
(require 'subr-x)

(defun agent-shell-cursor-review--extract (params session-id)
  "Extract a review snapshot from PARAMS for SESSION-ID.

Return nil for an unsupported or ambiguous request.  For example, a
Bash request with command `pwd' yields an alist containing a `:command'
entry.  A request with no raw input yields nil."
  (let* ((tool-call (map-elt params 'toolCall))
         (input (map-elt tool-call 'rawInput))
         (command (map-elt input 'command))
         (description (map-elt input 'description))
         (tool (map-nested-elt tool-call '(_meta x.ai/tool)))
         (tool-input (map-elt tool 'input))
         (requesting-session (map-nested-elt tool-call '(_meta x.ai/requestingSessionId))))
    (when (and (stringp session-id)
               (equal (map-elt params 'sessionId) session-id)
               (or (null requesting-session) (equal requesting-session session-id))
               (stringp (map-elt tool-call 'toolCallId))
               (equal (map-elt tool-call 'kind) "execute")
               (equal (map-elt input 'variant) "Bash")
               (equal (map-elt tool 'name) "run_terminal_command")
               (or (null tool-input) (equal (map-elt tool-input 'command) command))
               (stringp command)
               (not (string-empty-p (string-trim command)))
               (<= (string-bytes command) 8192)
               (or (null description) (and (stringp description)
                                           (<= (string-bytes description) 512)))
               (map-contains-key input 'is_background)
               ;; ACP currently decodes both JSON false and null as nil.
               (null (map-elt input 'is_background))
               (proper-list-p input)
               (= (length input) (length (seq-uniq (mapcar #'car input))))
               (seq-every-p (lambda (entry)
                              (memq (car entry) '(variant command description is_background)))
                            input))
      (list (cons :command command)
            (cons :description description)
            (cons :tool-call-id (map-elt tool-call 'toolCallId))))))

(provide 'agent-shell-cursor-review)
;;; agent-shell-cursor-review.el ends here
