;;; agent-shell-cursor-review.el --- Cursor permission review -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Extract commands from Cursor's ACP permission requests.

;;; Code:

(require 'agent-shell-review)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defvar agent-shell-cursor-review-model nil
  "Model name used by the Cursor permission reviewer.")

(defvar agent-shell-cursor-review-timeout 15
  "Maximum time in seconds to wait for a review.")

(defvar agent-shell-cursor-review-launch-function nil
  "Backend function called with a review snapshot and completion callback.")

(defvar-local agent-shell-cursor-review--subscription nil
  "Subscription token for the current buffer's review events.")

(declare-function agent-shell--state "agent-shell")
(declare-function agent-shell-subscribe-to "agent-shell")
(declare-function agent-shell-unsubscribe "agent-shell")
(declare-function agent-shell--update-fragment "agent-shell")

(defun agent-shell-cursor-review--parse-output (output)
  "Decode a successful Cursor JSON OUTPUT into a review result.

Return nil for incomplete, malformed or ambiguous output."
  (condition-case nil
      (let* ((outer (json-parse-string output :object-type 'alist :array-type 'list
                                       :null-object nil :false-object :false))
             (keys (mapcar #'car outer)))
        (when (and (equal (map-elt outer 'type) "result")
                   (equal (map-elt outer 'subtype) "success")
                   (eq (map-elt outer 'is_error) :false)
                   (= (length keys) (length (seq-uniq keys)))
                   (stringp (map-elt outer 'result)))
          (let* ((inner (json-parse-string (map-elt outer 'result) :object-type 'alist
                                           :array-type 'list :null-object nil :false-object :false))
                 (decision (map-elt inner 'decision))
                 (reason (map-elt inner 'reason))
                 (result (list (cons :decision (cdr (assoc decision '(("approve" . approve)
                                                                        ("deny" . deny)
                                                                        ("manual" . manual)))))
                               (cons :reason reason))))
            (when (and (proper-list-p inner)
                       (= (length inner) 2)
                       (= (seq-count (lambda (entry) (eq (car-safe entry) 'decision)) inner) 1)
                       (= (seq-count (lambda (entry) (eq (car-safe entry) 'reason)) inner) 1)
                       (agent-shell-review--valid-result-p result))
              result))))
    (error nil)))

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

(defun agent-shell-cursor-review--cancel-all (state)
  "Cancel outstanding reviews in STATE."
  (let ((jobs (map-elt state :review-jobs)))
    (setf (map-elt state :review-jobs) nil)
    (dolist (entry jobs)
      (when-let* ((job (map-elt (cdr entry) :job)))
        (agent-shell-review--cancel job)))))

(defun agent-shell-cursor-review--event (event)
  "Handle a permission EVENT in the current shell."
  (let* ((state (agent-shell--state))
         (data (map-elt event :data))
         (id (map-elt data :request-id)))
    (pcase (map-elt event :event)
      ('permission-request
       (when-let* (((not (map-elt state :peer-turn)))
                   ((map-contains-key data :request-id))
                   ((or (stringp id) (numberp id)))
                   (snapshot (agent-shell-cursor-review--extract
                              (map-elt data :acp-params)
                              (map-nested-elt state '(:session :id)))))
         (let* ((buffer (current-buffer))
                (client (map-elt state :client))
                (session (map-nested-elt state '(:session :id)))
                (old (map-elt (map-elt state :review-jobs) id))
                (record (list (cons :job nil)))
                (payload (append snapshot (list (cons :model agent-shell-cursor-review-model)))))
           (when-let* ((job (map-elt old :job)))
             (agent-shell-review--cancel job))
           (setf (map-elt state :review-jobs)
                 (cons (cons id record) (map-delete (map-elt state :review-jobs) id)))
           (map-put! record :job
                     (agent-shell-review--start
                      payload agent-shell-cursor-review-launch-function
                      agent-shell-cursor-review-timeout
                      (lambda (result)
                        (when (buffer-live-p buffer)
                          (with-current-buffer buffer
                            (when (and (eq state agent-shell--state)
                                       (eq client (map-elt state :client))
                                       (equal session (map-nested-elt state '(:session :id)))
                                       (eq record (map-elt (map-elt state :review-jobs) id))
                                       (equal id (map-nested-elt
                                                  state (list :tool-calls
                                                              (map-elt snapshot :tool-call-id)
                                                              :permission-request-id))))
                              (setf (map-elt state :review-jobs)
                                    (map-delete (map-elt state :review-jobs) id))
                              (agent-shell--update-fragment
                               :state state
                               :block-id (format "review-%s" (map-elt snapshot :tool-call-id))
                               :body (format "Review: %s — %s"
                                             (map-elt result :decision)
                                             (map-elt result :reason))
                               :expanded t
                               :above-last-prompt t))))))))))
      ('permission-response
       (when-let* ((record (map-elt (map-elt state :review-jobs) id)))
         (setf (map-elt state :review-jobs) (map-delete (map-elt state :review-jobs) id))
         (when-let* ((job (map-elt record :job)))
           (agent-shell-review--cancel job))))
      ((or 'clean-up 'error 'turn-complete)
       (agent-shell-cursor-review--cancel-all state)))))

;;;###autoload
(define-minor-mode agent-shell-cursor-review-mode
  "Show independent review suggestions for Cursor permission requests."
  :lighter " Review"
  (if agent-shell-cursor-review-mode
      (if (and (derived-mode-p 'agent-shell-mode)
               (eq (map-nested-elt (agent-shell--state) '(:agent-config :identifier)) 'cursor)
               (stringp agent-shell-cursor-review-model)
               (not (string-empty-p agent-shell-cursor-review-model))
               (functionp agent-shell-cursor-review-launch-function))
          (unless agent-shell-cursor-review--subscription
            (setq agent-shell-cursor-review--subscription
                  (agent-shell-subscribe-to :shell-buffer (current-buffer)
                                            :on-event #'agent-shell-cursor-review--event)))
        (setq agent-shell-cursor-review-mode nil)
        (user-error "Cursor review needs a Cursor shell, model, and review backend"))
    (when agent-shell-cursor-review--subscription
      (agent-shell-unsubscribe :subscription agent-shell-cursor-review--subscription)
      (setq agent-shell-cursor-review--subscription nil))
    (when (derived-mode-p 'agent-shell-mode)
      (agent-shell-cursor-review--cancel-all (agent-shell--state)))))

(provide 'agent-shell-cursor-review)
;;; agent-shell-cursor-review.el ends here
