;;; agent-shell-peers-list-tests.el --- Peer dashboard tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-peers-list)

(ert-deftest agent-shell-peers-list-limits-rows-to-origin-project-test ()
  "The dashboard uses stable peer objects and excludes other projects."
  (let ((origin (generate-new-buffer " *peer-origin*"))
        (agent-shell-peers--registrations nil))
    (unwind-protect
        (let* ((peer (list (cons :alias "builder") (cons :root "/project")
                           (cons :buffer origin) (cons :queue nil)))
               (other (list (cons :alias "builder") (cons :root "/other")
                            (cons :buffer origin) (cons :queue nil))))
          (with-current-buffer origin
            (setq-local agent-shell--state (agent-shell--make-state :buffer origin))
            (map-put! agent-shell--state :peer-registration peer))
          (setq agent-shell-peers--registrations (list other peer))
          (with-temp-buffer
            (agent-shell-peers-list-mode)
            (setq agent-shell-peers-list--origin origin)
            (cl-letf (((symbol-function 'agent-shell-peers-list--status) (lambda (_) "Ready")))
              (agent-shell-peers-list--refresh))
            (should (= (length tabulated-list-entries) 1))
            (should (eq (caar tabulated-list-entries) peer))))
      (kill-buffer origin))))

(provide 'agent-shell-peers-list-tests)
;;; agent-shell-peers-list-tests.el ends here
