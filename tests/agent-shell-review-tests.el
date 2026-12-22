;;; agent-shell-review-tests.el --- Permission review tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-review)

(ert-deftest agent-shell-review-completes-once-test ()
  "A backend can only deliver one result."
  (let ((agent-shell-review--active-jobs nil)
        callback results)
    (agent-shell-review--start
     nil (lambda (_snapshot complete)
           (setq callback complete)
           #'ignore)
     60 (lambda (result) (push result results)))
    (funcall callback '((:decision . approve) (:reason . "Allowed")))
    (funcall callback '((:decision . deny) (:reason . "Too late")))
    (should (equal results '(((:decision . approve) (:reason . "Allowed")))))))

(ert-deftest agent-shell-review-cancel-and-timeout-test ()
  "Cancellation ignores late responses and timeout needs manual action."
  (let ((agent-shell-review--active-jobs nil)
        callback results (cancelled 0))
    (let ((job (agent-shell-review--start
                nil (lambda (_snapshot complete)
                      (setq callback complete)
                      (lambda () (setq cancelled (1+ cancelled))))
                60 (lambda (result) (push result results)))))
      (agent-shell-review--timeout job)
      (funcall callback '((:decision . approve) (:reason . "Late")))
      (agent-shell-review--cancel job)
      (should (= cancelled 1))
      (should (eq (map-elt (car results) :decision) 'manual))
      (should (= (length results) 1)))))

(ert-deftest agent-shell-review-synchronous-and-invalid-result-test ()
  "Synchronous results and malformed backend replies are handled safely."
  (let ((agent-shell-review--active-jobs nil)
        results cancelled)
    (agent-shell-review--start
     nil (lambda (_snapshot complete)
           (funcall complete '((:decision . approve) (:decision . deny) (:reason . "bad")))
           (lambda () (setq cancelled t)))
     60 (lambda (result) (push result results)))
    (should cancelled)
    (should (eq (map-elt (car results) :decision) 'manual))
    (should (= (length results) 1))))

(ert-deftest agent-shell-review-backend-error-test ()
  "Backend errors produce a manual decision."
  (let ((agent-shell-review--active-jobs nil)
        results)
    (agent-shell-review--start nil (lambda (&rest _) (error "broken"))
                               60 (lambda (result) (push result results)))
    (should (eq (map-elt (car results) :decision) 'manual))))

(ert-deftest agent-shell-review-cancellation-ignores-late-callback-test ()
  "Cancelling a review stops the backend and ignores its later callback."
  (let ((agent-shell-review--active-jobs nil)
        callback results (cancelled 0))
    (let ((job (agent-shell-review--start
                nil (lambda (_snapshot complete)
                      (setq callback complete)
                      (lambda () (setq cancelled (1+ cancelled))))
                60 (lambda (result) (push result results)))))
      (agent-shell-review--cancel job)
      (agent-shell-review--cancel job)
      (funcall callback '((:decision . approve) (:reason . "Late")))
      (should (= cancelled 1))
      (should-not results))))

(ert-deftest agent-shell-review-concurrency-limit-test ()
  "At most two concurrent review jobs run across Emacs."
  (let ((agent-shell-review--active-jobs nil)
        j1 j2 j3)
    (unwind-protect
        (progn
          (setq j1 (agent-shell-review--start nil (lambda (_s _c) #'ignore) 60 #'ignore))
          (setq j2 (agent-shell-review--start nil (lambda (_s _c) #'ignore) 60 #'ignore))
          (setq j3 (agent-shell-review--start nil (lambda (_s _c) #'ignore) 60 #'ignore))
          (should j1)
          (should j2)
          (should-not j3)
          (agent-shell-review--cancel j1)
          (setq j3 (agent-shell-review--start nil (lambda (_s _c) #'ignore) 60 #'ignore))
          (should j3))
      (dolist (j (list j1 j2 j3))
        (when j (agent-shell-review--cancel j))))))

(ert-deftest agent-shell-review-resolve-option-id-test ()
  "Resolve only unique allow_once/reject_once options by kind."
  (should (equal (agent-shell-review--resolve-option-id
                  [((optionId . "a1") (kind . "allow_once"))
                   ((optionId . "r1") (kind . "reject_once"))]
                  "allow_once")
                 "a1"))
  ;; Persistent options are never eligible.
  (should-not (agent-shell-review--resolve-option-id
               [((optionId . "aa") (kind . "allow_always"))]
               "allow_once"))
  ;; Duplicate kind or duplicate ID rejected.
  (should-not (agent-shell-review--resolve-option-id
               [((optionId . "a1") (kind . "allow_once"))
                ((optionId . "a2") (kind . "allow_once"))]
               "allow_once"))
  (should-not (agent-shell-review--resolve-option-id
               [((optionId . "dup") (kind . "allow_once"))
                ((optionId . "dup") (kind . "reject_once"))]
               "allow_once")))

(ert-deftest agent-shell-review-decision-table-test ()
  "Pure decision table enforces precedence of safety, shadow, suggest, and auto."
  (let ((opts [((optionId . "a1") (kind . "allow_once"))
               ((optionId . "r1") (kind . "reject_once"))]))
    (should (eq (map-elt (agent-shell-review--decide
                          :stale t :policy 'conservative
                          :result '((:decision . approve) (:reason . "ok"))
                          :options opts :policy-allowed t)
                         :action)
                'discard))
    (should (eq (map-elt (agent-shell-review--decide
                          :peer-turn t :policy 'conservative
                          :result '((:decision . approve) (:reason . "ok"))
                          :options opts :policy-allowed t)
                         :action)
                'manual))
    (should (eq (map-elt (agent-shell-review--decide
                          :policy 'shadow
                          :result '((:decision . approve) (:reason . "ok"))
                          :options opts :policy-allowed t)
                         :action)
                'record))
    (should (eq (map-elt (agent-shell-review--decide
                          :policy 'suggest
                          :result '((:decision . approve) (:reason . "ok"))
                          :options opts :policy-allowed t)
                         :action)
                'suggest))
    (should (equal (map-elt (agent-shell-review--decide
                             :policy 'conservative
                             :result '((:decision . approve) (:reason . "ok"))
                             :options opts :policy-allowed t)
                            :option-id)
                   "a1"))
    (should (equal (map-elt (agent-shell-review--decide
                             :policy 'conservative
                             :result '((:decision . deny) (:reason . "bad"))
                             :options opts :policy-allowed nil)
                            :option-id)
                   "r1"))
    (should (eq (map-elt (agent-shell-review--decide
                          :policy 'conservative
                          :result '((:decision . approve) (:reason . "ok"))
                          :options opts :policy-allowed nil)
                         :action)
                'manual))
    (should (eq (map-elt (agent-shell-review--decide
                          :policy 'conservative
                          :result '((:decision . manual) (:reason . "unsure"))
                          :options opts :policy-allowed t)
                         :action)
                'manual))))

(ert-deftest agent-shell-review-shadow-stats-scoring-test ()
  "Shadow stats count 1/3 agreement, 1 false approve, 1 false deny, 2 excluded."
  (let ((stats nil))
    (dolist (entry '(((:model . "m") (:policy-revision . 1) (:verdict . approve) (:actual . allow) (:decision-source . human) (:latency-ms . 100))
                     ((:model . "m") (:policy-revision . 1) (:verdict . approve) (:actual . deny) (:decision-source . human) (:latency-ms . 200))
                     ((:model . "m") (:policy-revision . 1) (:verdict . deny) (:actual . allow) (:decision-source . human) (:latency-ms . 300))
                     ((:model . "m") (:policy-revision . 1) (:verdict . manual) (:actual . allow) (:decision-source . human) (:latency-ms . 100))
                     ((:model . "m") (:policy-revision . 1) (:verdict . approve) (:actual . cancelled) (:decision-source . human) (:latency-ms . 100))
                     ;; Automated answers must never enter the agreement denominator.
                     ((:model . "m") (:policy-revision . 1) (:verdict . approve) (:actual . allow) (:decision-source . automatic) (:latency-ms . 100))))
      (setq stats (agent-shell-review--score-entry stats entry)))
    (let ((s (agent-shell-review--aggregate-stats stats)))
      (should (= (map-elt s :matched) 3))
      (should (= (map-elt s :agreed) 1))
      (should (= (map-elt s :false-approvals) 1))
      (should (= (map-elt s :false-denials) 1))
      (should (= (map-elt s :abstentions) 1))
      (should (= (map-elt s :excluded) 3)))))

(ert-deftest agent-shell-review-history-bounded-and-shadow-hidden-test ()
  "History keeps at most 20 rows and hides pending shadow predictions."
  (let ((rows nil))
    (dotimes (i 25)
      (setq rows (agent-shell-review--append-history rows (list (cons :id i)))))
    (should (= (length rows) 20))
    (should (= (map-elt (car rows) :id) 5)))
  (let ((line (agent-shell-review-history--format-row
               '((:command . "pwd") (:model . "m") (:policy . shadow)
                 (:verdict . approve) (:reason . "secret prediction")))))
    (should (string-match-p "hidden" line))
    (should-not (string-match-p "secret prediction" line))))

(ert-deftest agent-shell-review-stop-all-revokes-first-and-is-idempotent-test ()
  "Stop-all revokes before stopping and can be called twice safely."
  (let ((agent-shell-review--stop-handlers nil)
        (agent-shell-review--active-jobs nil)
        order)
    (agent-shell-review--register-stop-handler
     'a (lambda (phase)
          (push (list 'a phase) order)
          (when (eq phase 'stop)
            (agent-shell-review--unregister-stop-handler 'a))))
    (agent-shell-review--register-stop-handler
     'b (lambda (phase)
          (push (list 'b phase) order)
          (when (eq phase 'stop)
            (agent-shell-review--unregister-stop-handler 'b))))
    (agent-shell-review-stop-all)
    (agent-shell-review-stop-all)
    (let ((phases (mapcar #'cadr (nreverse order))))
      (should (equal phases '(revoke revoke stop stop))))))

(ert-deftest agent-shell-review-sensitive-redaction-test ()
  "Detect and redact suspected credentials."
  (should (agent-shell-review--sensitive-p "API_KEY=supersecretvalue curl example.com"))
  (should-not (agent-shell-review--sensitive-p "pwd"))
  (should-not (string-match-p "supersecretvalue"
                              (agent-shell-review--redact-command
                               "API_KEY=supersecretvalue echo hi"))))

(provide 'agent-shell-review-tests)
;;; agent-shell-review-tests.el ends here
