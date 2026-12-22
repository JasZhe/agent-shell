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

(ert-deftest agent-shell-peers-list-rename-cancel-and-history-test ()
  "Renaming keeps stable identity, cancel closes one exchange, history renders."
  (let ((origin (generate-new-buffer " *peer-dash-a*"))
        (other (generate-new-buffer " *peer-dash-b*"))
        (agent-shell-peers--registrations nil)
        (agent-shell-peers--exchanges nil)
        (agent-shell-peers--history nil))
    (unwind-protect
        (let* ((scope (agent-shell-peers--make-scope 'project "/project"))
               (peer-a (list (cons :alias "a") (cons :root "/project") (cons :scope scope)
                             (cons :buffer origin) (cons :client origin) (cons :session-id "sa")
                             (cons :queue nil)))
               (peer-b (list (cons :alias "b") (cons :root "/project") (cons :scope scope)
                             (cons :buffer other) (cons :client other) (cons :session-id "sb")
                             (cons :queue nil)))
               (exchange (list (cons :id "q1") (cons :sender peer-a) (cons :recipient peer-b)
                               (cons :scope scope) (cons :mode 'ask)
                               (cons :deadline (+ (float-time) 60)))))
          (dolist (spec `((,origin ,peer-a "sa") (,other ,peer-b "sb")))
            (with-current-buffer (car spec)
              (setq-local agent-shell--state (agent-shell--make-state :buffer (car spec)))
              (map-put! agent-shell--state :peer-registration (cadr spec))
              (map-put! agent-shell--state :client (car spec))
              (map-put! agent-shell--state :session `((:id . ,(nth 2 spec))))))
          (setq agent-shell-peers--registrations (list peer-a peer-b))
          (setq agent-shell-peers--exchanges (list exchange))
          (with-current-buffer origin (rename-buffer " *peer-dash-a-renamed*"))
          (with-temp-buffer
            (agent-shell-peers-list-mode)
            (setq agent-shell-peers-list--origin origin)
            (cl-letf (((symbol-function 'agent-shell-peers-list--status) (lambda (_) "Ready")))
              (agent-shell-peers-list--revert-with-history)
              (goto-char (point-min))
              (should (eq (tabulated-list-get-id) peer-a))
              (agent-shell-peers-list-cancel)
              (should-not agent-shell-peers--exchanges)
              (should (string-match-p "cancelled" (buffer-string))))))
      (when (buffer-live-p origin) (kill-buffer origin))
      (when (buffer-live-p other) (kill-buffer other)))))

(ert-deftest agent-shell-peers-list-cleanup-unregisters-listener-test ()
  "Killing the dashboard buffer removes its change listener."
  (let ((agent-shell-peers--change-listeners nil)
        (buf (generate-new-buffer " *peer-dash-kill*")))
    (with-current-buffer buf
      (agent-shell-peers-list-mode)
      (let ((fn (lambda () nil)))
        (setq agent-shell-peers-list--listener fn)
        (agent-shell-peers--add-change-listener fn)))
    (should (= (length agent-shell-peers--change-listeners) 1))
    (kill-buffer buf)
    (should-not agent-shell-peers--change-listeners)))

(provide 'agent-shell-peers-list-tests)
;;; agent-shell-peers-list-tests.el ends here
