;;; agent-shell-review-tests.el --- Permission review tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-review)

(ert-deftest agent-shell-review-completes-once-test ()
  "A backend can only deliver one result."
  (let (callback results)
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
  (let (callback results (cancelled 0))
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
  (let (results cancelled)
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
  (let (results)
    (agent-shell-review--start nil (lambda (&rest _) (error "broken"))
                               60 (lambda (result) (push result results)))
    (should (eq (map-elt (car results) :decision) 'manual))))

(ert-deftest agent-shell-review-cancellation-ignores-late-callback-test ()
  "Cancelling a review stops the backend and ignores its later callback."
  (let (callback results (cancelled 0))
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

(provide 'agent-shell-review-tests)
;;; agent-shell-review-tests.el ends here
