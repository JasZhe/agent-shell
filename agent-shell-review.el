;;; agent-shell-review.el --- Asynchronous permission reviews -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Lifecycle support for isolated permission-review backends.

;;; Code:

(require 'map)
(require 'seq)
(require 'subr-x)

(defun agent-shell-review--valid-result-p (result)
  "Return non-nil when RESULT contains a valid decision and reason."
  (and (proper-list-p result)
       (= (length result) 2)
       (= (seq-count (lambda (entry) (eq (car-safe entry) :decision)) result) 1)
       (= (seq-count (lambda (entry) (eq (car-safe entry) :reason)) result) 1)
       (memq (map-elt result :decision) '(approve deny manual))
       (stringp (map-elt result :reason))
       (not (string-empty-p (string-trim (map-elt result :reason))))
       (<= (length (map-elt result :reason)) 240)))

(defun agent-shell-review--finish (job result)
  "Finish JOB once with RESULT, ignoring callbacks after cancellation."
  (when (eq (map-elt job :status) 'running)
    (map-put! job :status 'finished)
    (when-let* ((timer (map-elt job :timer)))
      (cancel-timer timer))
    (funcall (map-elt job :complete)
             (if (agent-shell-review--valid-result-p result)
                 result
               '((:decision . manual) (:reason . "Review failed or returned an invalid result."))))))

(defun agent-shell-review--cancel (job)
  "Cancel JOB and ignore any subsequent backend result."
  (when (eq (map-elt job :status) 'running)
    (map-put! job :status 'cancelled)
    (when-let* ((timer (map-elt job :timer)))
      (cancel-timer timer))
    (when-let* ((cancel (map-elt job :cancel)))
      (funcall cancel))))

(defun agent-shell-review--timeout (job)
  "Stop a timed out JOB and report that a manual decision is needed."
  (when (eq (map-elt job :status) 'running)
    (let ((cancel (map-elt job :cancel)))
      (unwind-protect
          (agent-shell-review--finish
           job '((:decision . manual) (:reason . "Review timed out.")))
        (when cancel
          (funcall cancel))))))

(defun agent-shell-review--start (snapshot launch timeout complete)
  "Start a review of SNAPSHOT with LAUNCH, TIMEOUT seconds and COMPLETE.
LAUNCH receives the snapshot and a callback and returns a cancellation function."
  (let ((job (list (cons :status 'running) (cons :complete complete)
                   (cons :timer nil) (cons :cancel nil))))
    (map-put! job :timer (run-at-time timeout nil #'agent-shell-review--timeout job))
    (condition-case nil
        (let ((cancel (funcall launch snapshot
                               (lambda (result) (agent-shell-review--finish job result)))))
          (unless (functionp cancel)
            (error "Review backend did not return a cancel function"))
          (if (eq (map-elt job :status) 'running)
              (map-put! job :cancel cancel)
            (funcall cancel)))
      (error (agent-shell-review--finish job nil)))
    job))

(provide 'agent-shell-review)
;;; agent-shell-review.el ends here
