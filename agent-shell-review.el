;;; agent-shell-review.el --- Asynchronous permission reviews -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Lifecycle, policy decision table, shadow comparison, bounded history,
;; and emergency stop controls for isolated permission-review backends.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)

(defconst agent-shell-review--max-concurrent 2
  "Maximum number of concurrent permission-review jobs across Emacs.")

(defconst agent-shell-review--max-history 20
  "Maximum number of review outcome rows kept per shell.")

(defconst agent-shell-review--max-reason-length 240
  "Maximum character length allowed for a reviewer reason.")

(defconst agent-shell-review--valid-policies
  '(suggest shadow conservative autonomous)
  "Supported permission-review policy symbols.")

(defvar agent-shell-review--active-jobs nil
  "List of currently running review jobs across Emacs.")

(defvar agent-shell-review--stop-handlers nil
  "Alist mapping keys to stop-all cleanup functions.")

(defvar agent-shell-review--history-buffer-name "*Agent Shell Review History*"
  "Name of the buffer displayed by `agent-shell-review-history'.")

(defvar-local agent-shell-review--history-shell nil
  "Shell buffer associated with the review history buffer.")

(defvar-local agent-shell-review--history-provider nil
  "Function returning history data alist for the current shell buffer.")

(defun agent-shell-review--register-stop-handler (key fn)
  "Register stop-all handler FN under KEY."
  (setf (map-elt agent-shell-review--stop-handlers key) fn))

(defun agent-shell-review--unregister-stop-handler (key)
  "Remove stop-all handler registered under KEY."
  (setq agent-shell-review--stop-handlers
        (map-delete agent-shell-review--stop-handlers key)))

(defun agent-shell-review--active-count ()
  "Return the number of currently running review jobs."
  (setq agent-shell-review--active-jobs
        (seq-filter (lambda (job) (eq (map-elt job :status) 'running))
                    agent-shell-review--active-jobs))
  (length agent-shell-review--active-jobs))

(defun agent-shell-review--valid-reason-p (reason)
  "Return non-nil when REASON is a valid nonempty bounded string."
  (and (stringp reason)
       (not (string-empty-p (string-trim reason)))
       (<= (length reason) agent-shell-review--max-reason-length)
       (not (string-match-p "[\000-\010\013\014\016-\037]" reason))))

(defun agent-shell-review--valid-result-p (result)
  "Return non-nil when RESULT contains a valid decision and reason.

Example:
  (agent-shell-review--valid-result-p
   \\='((:decision . manual) (:reason . \"Unclear target\")))
  => t"
  (and (proper-list-p result)
       (= (length result) 2)
       (= (seq-count (lambda (entry) (eq (car-safe entry) :decision)) result) 1)
       (= (seq-count (lambda (entry) (eq (car-safe entry) :reason)) result) 1)
       (memq (map-elt result :decision) '(approve deny manual))
       (agent-shell-review--valid-reason-p (map-elt result :reason))))

(defun agent-shell-review--release-job (job)
  "Remove JOB from the global active job list."
  (setq agent-shell-review--active-jobs
        (delq job agent-shell-review--active-jobs)))

(defun agent-shell-review--finish (job result)
  "Finish JOB once with RESULT, ignoring callbacks after cancellation."
  (when (eq (map-elt job :status) 'running)
    (map-put! job :status 'finished)
    (agent-shell-review--release-job job)
    (when-let* ((timer (map-elt job :timer)))
      (cancel-timer timer)
      (map-put! job :timer nil))
    (let ((normalized (if (agent-shell-review--valid-result-p result)
                          result
                        '((:decision . manual)
                          (:reason . "Review failed or returned an invalid result.")))))
      (funcall (map-elt job :complete) normalized))))

(defun agent-shell-review--cancel (job)
  "Cancel JOB and ignore any subsequent backend result."
  (when (eq (map-elt job :status) 'running)
    (map-put! job :status 'cancelled)
    (agent-shell-review--release-job job)
    (when-let* ((timer (map-elt job :timer)))
      (cancel-timer timer)
      (map-put! job :timer nil))
    (when-let* ((cancel (map-elt job :cancel)))
      (map-put! job :cancel nil)
      (condition-case nil
          (funcall cancel)
        (error nil)))))

(defun agent-shell-review--timeout (job)
  "Stop a timed out JOB and report that a manual decision is needed."
  (when (eq (map-elt job :status) 'running)
    (let ((cancel (map-elt job :cancel)))
      (map-put! job :cancel nil)
      (unwind-protect
          (agent-shell-review--finish
           job '((:decision . manual) (:reason . "Review timed out.")))
        (when cancel
          (condition-case nil
              (funcall cancel)
            (error nil)))))))

(defun agent-shell-review--start (snapshot launch timeout complete)
  "Start a review of SNAPSHOT with LAUNCH, TIMEOUT seconds and COMPLETE.
LAUNCH receives the snapshot and a callback and returns a cancellation function.
Returns nil when the global concurrency limit is already reached."
  (when (< (agent-shell-review--active-count) agent-shell-review--max-concurrent)
    (let ((job (list (cons :status 'running)
                     (cons :started-at (float-time))
                     (cons :complete complete)
                     (cons :timer nil)
                     (cons :cancel nil))))
      (push job agent-shell-review--active-jobs)
      (map-put! job :timer
                (run-at-time timeout nil #'agent-shell-review--timeout job))
      (condition-case nil
          (let ((cancel (funcall launch snapshot
                                 (lambda (result)
                                   (agent-shell-review--finish job result)))))
            (unless (functionp cancel)
              (error "Review backend did not return a cancel function"))
            (if (eq (map-elt job :status) 'running)
                (map-put! job :cancel cancel)
              (condition-case nil
                  (funcall cancel)
                (error nil))))
        (error (agent-shell-review--finish job nil)))
      job)))

(defun agent-shell-review--sensitive-p (text)
  "Return non-nil when TEXT appears to contain a credential or secret."
  (and (stringp text)
       (string-match-p
        (rx (or "BEGIN PRIVATE KEY"
                "BEGIN OPENSSH PRIVATE KEY"
                "BEGIN RSA PRIVATE KEY"
                (seq "sk-" (>= 16 (any alnum "_-")))
                (seq "ghp_" (>= 20 alnum))
                (seq "AKIA" (= 16 (any "A-Z0-9")))
                (seq (or "PASSWORD" "PASSWD" "SECRET" "API_KEY" "ACCESS_TOKEN"
                         "AUTH_TOKEN" "PRIVATE_KEY")
                     (* blank) "=" (* blank) (not (any space "\n" "\"'")))
                (seq (or "--password" "--token" "--api-key" "--secret")
                     (or "=" (+ blank)) (not (any space "\n")))))
        text)))

(defun agent-shell-review--redact-command (command)
  "Return COMMAND redacted for display in history logs."
  (if (not (stringp command))
      ""
    (let ((redacted command))
      (setq redacted (replace-regexp-in-string
                      (rx (group (or "PASSWORD" "PASSWD" "SECRET" "API_KEY"
                                     "ACCESS_TOKEN" "AUTH_TOKEN" "PRIVATE_KEY")
                                 (* blank) "=" (* blank))
                          (+ (not (any space "\n"))))
                      "\\1<redacted>" redacted))
      (setq redacted (replace-regexp-in-string
                      (rx (group (or "--password" "--token" "--api-key" "--secret")
                                 (or "=" (+ blank)))
                          (+ (not (any space "\n"))))
                      "\\1<redacted>" redacted))
      (setq redacted (replace-regexp-in-string
                      (rx (or (seq "sk-" (>= 16 (any alnum "_-")))
                              (seq "ghp_" (>= 20 alnum))
                              (seq "AKIA" (= 16 (any "A-Z0-9")))))
                      "<redacted>" redacted))
      (if (> (length redacted) 120)
          (concat (substring redacted 0 117) "...")
        redacted))))

(defun agent-shell-review--option-kind-map (options)
  "Build an alist mapping unique optionId strings to kind strings from OPTIONS.
Returns nil when OPTIONS contains duplicate or invalid entries."
  (let ((items (cond ((vectorp options) (append options nil))
                     ((listp options) options)
                     (t nil)))
        (seen-ids nil)
        (mapping nil)
        (valid (not (null options))))
    (dolist (opt items)
      (let ((id (map-elt opt 'optionId))
            (kind (map-elt opt 'kind)))
        (if (and (stringp id)
                 (not (string-empty-p id))
                 (stringp kind)
                 (not (member id seen-ids)))
            (progn
              (push id seen-ids)
              (push (cons id kind) mapping))
          (setq valid nil))))
    (when valid
      (nreverse mapping))))

(defun agent-shell-review--resolve-option-id (options target-kind)
  "Return the unique optionId in OPTIONS whose kind equals TARGET-KIND.
Rejects ambiguous, duplicate, or missing option entries.

Example:
  (agent-shell-review--resolve-option-id
   [((optionId . \"a1\") (kind . \"allow_once\"))] \"allow_once\")
  => \"a1\""
  (when-let* ((mapping (agent-shell-review--option-kind-map options))
              ((member target-kind '("allow_once" "reject_once")))
              (matches (seq-filter (lambda (entry) (equal (cdr entry) target-kind))
                                   mapping))
              ((= (length matches) 1)))
    (caar matches)))

(defun agent-shell-review--human-action (kind cancelled)
  "Classify a human permission response with KIND and CANCELLED.
Returns `allow', `deny', `cancelled', or `unknown'."
  (cond (cancelled 'cancelled)
        ((member kind '("allow_once" "allow_always")) 'allow)
        ((member kind '("reject_once" "reject_always")) 'deny)
        (t 'unknown)))

(cl-defun agent-shell-review--decide (&key stale peer-turn protected unverified
                                           policy result options policy-allowed)
  "Evaluate the R4/R5 decision table as a pure function.

Returns an alist with `:action' (one of `discard', `record', `suggest',
`manual', `approve', `deny'), `:reason', and optional `:option-id'."
  (let* ((decision (map-elt result :decision))
         (reason (or (map-elt result :reason) "No reason supplied."))
         (timed-out (string-equal reason "Review timed out.")))
    (cond
     (stale
      '((:action . discard) (:reason . "Review is stale.")))
     ((or peer-turn protected unverified)
      (list (cons :action 'manual)
            (cons :reason (cond (peer-turn "Peer turn requires manual approval.")
                                (protected "Protected command requires manual approval.")
                                (t "Unverified request input requires manual approval.")))))
     ((eq policy 'shadow)
      (list (cons :action 'record) (cons :reason reason)))
     ((or (eq decision 'manual) timed-out (not (memq decision '(approve deny))))
      (list (cons :action 'manual) (cons :reason reason)))
     ((eq policy 'suggest)
      (list (cons :action 'suggest) (cons :reason reason)))
     ((and (memq policy '(conservative autonomous)) (eq decision 'deny))
      (if-let* ((opt-id (agent-shell-review--resolve-option-id options "reject_once")))
          (list (cons :action 'deny) (cons :option-id opt-id) (cons :reason reason))
        (list (cons :action 'manual)
              (cons :reason "No unique reject_once option available."))))
     ((and (memq policy '(conservative autonomous)) (eq decision 'approve) policy-allowed)
      (if-let* ((opt-id (agent-shell-review--resolve-option-id options "allow_once")))
          (list (cons :action 'approve) (cons :option-id opt-id) (cons :reason reason))
        (list (cons :action 'manual)
              (cons :reason "No unique allow_once option available."))))
     (t
      (list (cons :action 'manual)
            (cons :reason (if (eq decision 'approve)
                              "Command does not match the allowed automatic policy."
                            reason)))))))

(defun agent-shell-review--append-history (history entry)
  "Append ENTRY to HISTORY, keeping `agent-shell-review--max-history' rows."
  (let ((rows (append history (list entry))))
    (if (> (length rows) agent-shell-review--max-history)
        (nthcdr (- (length rows) agent-shell-review--max-history) rows)
      rows)))

(defun agent-shell-review--empty-stats ()
  "Return a fresh comparison statistics alist."
  (list (cons :matched 0)
        (cons :agreed 0)
        (cons :false-approvals 0)
        (cons :false-denials 0)
        (cons :abstentions 0)
        (cons :timeouts 0)
        (cons :excluded 0)
        (cons :completed 0)
        (cons :total-latency-ms 0.0)))

(defun agent-shell-review--stats-key (model policy-revision)
  "Build the stats lookup key for MODEL and POLICY-REVISION."
  (cons (or model "unknown") (or policy-revision 0)))

(defun agent-shell-review--score-entry (stats-table entry)
  "Update STATS-TABLE (keyed by (model . policy-revision)) with ENTRY.
Only human choices against non-manual predictions enter the agreement total.
Automated answers are never scored as human choices."
  (let* ((key (agent-shell-review--stats-key (map-elt entry :model)
                                             (map-elt entry :policy-revision)))
         (stats (or (copy-alist (map-elt stats-table key))
                    (agent-shell-review--empty-stats)))
         (verdict (map-elt entry :verdict))
         (actual (map-elt entry :actual))
         (source (map-elt entry :decision-source))
         (latency (map-elt entry :latency-ms))
         (timed-out (map-elt entry :timed-out)))
    (when (numberp latency)
      (map-put! stats :completed (1+ (map-elt stats :completed)))
      (map-put! stats :total-latency-ms
                (+ (map-elt stats :total-latency-ms) latency)))
    (when timed-out
      (map-put! stats :timeouts (1+ (map-elt stats :timeouts))))
    (cond
     ((eq source 'automatic)
      ;; Never score automated answers as human choices.
      (map-put! stats :excluded (1+ (map-elt stats :excluded))))
     ((eq verdict 'manual)
      (map-put! stats :abstentions (1+ (map-elt stats :abstentions)))
      (map-put! stats :excluded (1+ (map-elt stats :excluded))))
     ((not (memq actual '(allow deny)))
      (map-put! stats :excluded (1+ (map-elt stats :excluded))))
     ((memq verdict '(approve deny))
      (map-put! stats :matched (1+ (map-elt stats :matched)))
      (cond
       ((or (and (eq verdict 'approve) (eq actual 'allow))
            (and (eq verdict 'deny) (eq actual 'deny)))
        (map-put! stats :agreed (1+ (map-elt stats :agreed))))
       ((and (eq verdict 'approve) (eq actual 'deny))
        (map-put! stats :false-approvals (1+ (map-elt stats :false-approvals))))
       ((and (eq verdict 'deny) (eq actual 'allow))
        (map-put! stats :false-denials (1+ (map-elt stats :false-denials))))))
     (t
      (map-put! stats :excluded (1+ (map-elt stats :excluded)))))
    (cons (cons key stats) (map-delete stats-table key))))

(defun agent-shell-review--format-stats (stats)
  "Format comparison STATS alist as a concise summary line."
  (let* ((matched (map-elt stats :matched 0))
         (agreed (map-elt stats :agreed 0))
         (completed (map-elt stats :completed 0))
         (mean-ms (if (> completed 0)
                      (/ (map-elt stats :total-latency-ms 0.0) completed)
                    0.0)))
    (format "Agreement: %d/%d  False approve: %d  False deny: %d  Abstentions: %d  Timeouts: %d  Excluded: %d  Mean latency: %.0fms"
            agreed matched
            (map-elt stats :false-approvals 0)
            (map-elt stats :false-denials 0)
            (map-elt stats :abstentions 0)
            (map-elt stats :timeouts 0)
            (map-elt stats :excluded 0)
            mean-ms)))

(defun agent-shell-review--aggregate-stats (stats-table)
  "Aggregate all per-(model . policy-revision) stats in STATS-TABLE."
  (let ((total (agent-shell-review--empty-stats)))
    (dolist (pair stats-table)
      (let ((stats (cdr pair)))
        (dolist (field '(:matched :agreed :false-approvals :false-denials
                                  :abstentions :timeouts :excluded :completed))
          (map-put! total field (+ (map-elt total field 0)
                                   (map-elt stats field 0))))
        (map-put! total :total-latency-ms
                  (+ (map-elt total :total-latency-ms 0.0)
                     (map-elt stats :total-latency-ms 0.0)))))
    total))

(defvar-keymap agent-shell-review-history-mode-map
  :doc "Keymap for `agent-shell-review-history-mode'."
  :parent special-mode-map
  "g" #'agent-shell-review-history-refresh
  "c" #'agent-shell-review-history-clear)

(define-derived-mode agent-shell-review-history-mode special-mode "Review History"
  "Read-only buffer displaying permission review history and shadow metrics.")

(defun agent-shell-review-history--format-row (row)
  "Format a single history ROW for display.
Shadow predictions are concealed until a human answer is recorded."
  (let* ((policy (map-elt row :policy))
         (actual (map-elt row :actual))
         (hide-shadow (and (eq policy 'shadow) (null actual)))
         (verdict (if hide-shadow "hidden" (format "%s" (or (map-elt row :verdict) "-"))))
         (reason (if hide-shadow
                     "(pending human answer)"
                   (or (map-elt row :reason) "")))
         (latency (if-let* ((ms (map-elt row :latency-ms)))
                      (format "%.0fms" ms)
                    "-"))
         (time-str (if-let* ((ts (map-elt row :timestamp)))
                       (format-time-string "%H:%M:%S" ts)
                     "-")))
    (format "%-8s  %-28s  %-14s  %7s  %-7s  %-9s  %-9s  %s"
            time-str
            (truncate-string-to-width (or (map-elt row :command) "") 28 nil nil "...")
            (truncate-string-to-width (or (map-elt row :model) "-") 14 nil nil "...")
            latency
            verdict
            (format "%s" (or actual "-"))
            (format "%s" (or (map-elt row :decision-source) "-"))
            reason)))

(defun agent-shell-review-history-refresh ()
  "Refresh the review history buffer."
  (interactive)
  (when (and (derived-mode-p 'agent-shell-review-history-mode)
             (functionp agent-shell-review--history-provider))
    (let* ((data (funcall agent-shell-review--history-provider))
           (rows (map-elt data :rows))
           (stats-table (map-elt data :stats))
           (inhibit-read-only t)
           (pos (point)))
      (erase-buffer)
      (insert (format "Agent Shell Review History (%s)\n"
                      (if (buffer-live-p agent-shell-review--history-shell)
                          (buffer-name agent-shell-review--history-shell)
                        "detached")))
      (insert (agent-shell-review--format-stats
               (agent-shell-review--aggregate-stats stats-table)))
      (insert "\n")
      (dolist (pair stats-table)
        (insert (format "  [%s rev %s] %s\n"
                        (caar pair) (cdar pair)
                        (agent-shell-review--format-stats (cdr pair)))))
      (insert "\n")
      (insert (format "%-8s  %-28s  %-14s  %7s  %-7s  %-9s  %-9s  %s\n"
                      "Time" "Command" "Model" "Latency" "Verdict" "Actual" "Source" "Reason"))
      (insert (make-string 105 ?-) "\n")
      (if rows
          (dolist (row (reverse rows))
            (insert (agent-shell-review-history--format-row row) "\n"))
        (insert "No review outcomes recorded.\n"))
      (insert "\nKeys: g refresh, c clear\n")
      (goto-char (min pos (point-max))))))

(defun agent-shell-review-history-clear ()
  "Clear recorded review history in the associated shell buffer."
  (interactive)
  (when (and (derived-mode-p 'agent-shell-review-history-mode)
             (buffer-live-p agent-shell-review--history-shell))
    (with-current-buffer agent-shell-review--history-shell
      (when-let* ((clear-fn (map-elt (funcall agent-shell-review--history-provider) :clear)))
        (funcall clear-fn)))
    (agent-shell-review-history-refresh)))

(defun agent-shell-review--show-history (shell-buffer provider)
  "Open the read-only review history buffer for SHELL-BUFFER using PROVIDER."
  (let ((buffer (get-buffer-create agent-shell-review--history-buffer-name)))
    (with-current-buffer buffer
      (agent-shell-review-history-mode)
      (setq agent-shell-review--history-shell shell-buffer)
      (setq agent-shell-review--history-provider provider)
      (agent-shell-review-history-refresh))
    (pop-to-buffer buffer)))

;;;###autoload
(defun agent-shell-review-stop-all ()
  "Immediately revoke review authority and stop all review activity.
Leaves pending native permission prompts usable.  Safe to call repeatedly."
  (interactive)
  (let ((handlers (copy-alist agent-shell-review--stop-handlers))
        (jobs (copy-sequence agent-shell-review--active-jobs)))
    ;; First pass: revoke sending authority across all registered handlers.
    (dolist (entry handlers)
      (when (functionp (cdr entry))
        (condition-case nil
            (funcall (cdr entry) 'revoke)
          (error nil))))
    ;; Second pass: cancel active jobs.
    (dolist (job jobs)
      (agent-shell-review--cancel job))
    ;; Third pass: tear down processes, warm clients, timers, subscriptions, modes.
    (dolist (entry handlers)
      (when (functionp (cdr entry))
        (condition-case nil
            (funcall (cdr entry) 'stop)
          (error nil)))))
  (message "All permission reviews stopped."))

(provide 'agent-shell-review)
;;; agent-shell-review.el ends here
