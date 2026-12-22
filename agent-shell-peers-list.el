;;; agent-shell-peers-list.el --- Peer communication dashboard -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Inspect and manage registered local peer sessions, scopes, active
;; exchanges, deadlines, failures, and recent exchange metadata.

;;; Code:

(require 'agent-shell-peers)
(require 'map)
(require 'seq)
(require 'tabulated-list)

(defvar-local agent-shell-peers-list--origin nil
  "Shell buffer from which the dashboard was opened.")

(defvar-local agent-shell-peers-list--refresh-timer nil
  "Coalesced refresh timer for this dashboard buffer.")

(defvar-local agent-shell-peers-list--listener nil
  "Change listener registered while this dashboard buffer is alive.")

(defvar-keymap agent-shell-peers-list-mode-map
  :doc "Keymap for peer dashboard buffers."
  :parent tabulated-list-mode-map
  "RET" #'agent-shell-peers-list-visit
  "n" #'agent-shell-peers-list-notify
  "r" #'agent-shell-peers-list-resume
  "c" #'agent-shell-peers-list-cancel)

(define-derived-mode agent-shell-peers-list-mode tabulated-list-mode "Agent Peers"
  "Display the state of registered peer sessions and recent exchanges."
  (setq tabulated-list-format
        [("Scope" 14 t)
         ("Peer" 14 t)
         ("Provider" 12 t)
         ("Type" 7 t)
         ("Status" 20 t)
         ("Q" 3 t)
         ("Exchange" 10 t)
         ("Deadline" 8 t)
         ("Last failure" 26 t)])
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'agent-shell-peers-list--refresh nil t)
  (add-hook 'kill-buffer-hook #'agent-shell-peers-list--cleanup nil t)
  (setq-local revert-buffer-function
              (lambda (_ignore-auto _noconfirm)
                (agent-shell-peers-list--revert-with-history)))
  (tabulated-list-init-header))

(defun agent-shell-peers-list--cleanup ()
  "Cancel pending refresh timer and unregister view listener."
  (when agent-shell-peers-list--refresh-timer
    (cancel-timer agent-shell-peers-list--refresh-timer)
    (setq agent-shell-peers-list--refresh-timer nil))
  (when agent-shell-peers-list--listener
    (agent-shell-peers--remove-change-listener agent-shell-peers-list--listener)
    (setq agent-shell-peers-list--listener nil)))

(defun agent-shell-peers-list--schedule-refresh (buffer)
  "Coalesce a refresh for dashboard BUFFER without changing window focus."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (get-buffer-window buffer t)
                 (not agent-shell-peers-list--refresh-timer))
        (setq agent-shell-peers-list--refresh-timer
              (run-at-time 0 nil
                           (lambda ()
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer
                                 (setq agent-shell-peers-list--refresh-timer nil)
                                 (when (derived-mode-p 'agent-shell-peers-list-mode)
                                   (let ((saved-id (tabulated-list-get-id))
                                         (saved-pos (point)))
                                     (agent-shell-peers-list--refresh)
                                     (tabulated-list-print t)
                                     (agent-shell-peers-list--render-history)
                                     (agent-shell-peers-list--restore-point
                                      saved-id saved-pos))))))))))))

(defun agent-shell-peers-list--restore-point (saved-id saved-pos)
  "Restore point in the dashboard to row SAVED-ID or position SAVED-POS."
  (goto-char (point-min))
  (let ((found nil))
    (when saved-id
      (while (and (not found) (not (eobp)))
        (if (eq (tabulated-list-get-id) saved-id)
            (setq found t)
          (forward-line 1))))
    (unless found
      (goto-char (min (max saved-pos (point-min)) (point-max))))))

(defun agent-shell-peers-list--status (peer)
  "Return a descriptive availability status string for PEER."
  (cond
   ((not (agent-shell-peers--live-p peer)) "Offline")
   ((not (agent-shell-peers--scope-still-valid-p peer)) "Revoked")
   (t
    (with-current-buffer (map-elt peer :buffer)
      (cond
       ((agent-shell--permission-pending-p) "Awaiting permission")
       ((shell-maker-busy) "Busy")
       ((map-elt agent-shell--state :peer-turn) "Busy (peer turn)")
       ((agent-shell-peers--draft-present-p) "Waiting for draft")
       ((map-elt agent-shell--state :pending-prompts) "Waiting for queue")
       ((agent-shell-peers--ready-p peer) "Ready")
       (t "Offline"))))))

(defun agent-shell-peers-list--active-exchange (peer)
  "Return the most relevant open exchange involving PEER, if any."
  (seq-find (lambda (entry)
              (or (eq peer (map-elt entry :sender))
                  (eq peer (map-elt entry :recipient))))
            agent-shell-peers--exchanges))

(defun agent-shell-peers-list--deadline-text (exchange)
  "Return remaining time text for EXCHANGE."
  (if (not exchange)
      ""
    (let ((remaining (- (map-elt exchange :deadline) (float-time))))
      (if (<= remaining 0)
          "expired"
        (format "%ds" (truncate remaining))))))

(defun agent-shell-peers-list--origin-scope ()
  "Return the scope of the originating shell buffer, or nil."
  (when (buffer-live-p agent-shell-peers-list--origin)
    (when-let* ((state (buffer-local-value 'agent-shell--state
                                           agent-shell-peers-list--origin))
                (peer (map-elt state :peer-registration)))
      (agent-shell-peers--peer-scope peer))))

(defun agent-shell-peers-list--refresh ()
  "Refresh rows for registered peers in the originating scope."
  (let ((scope (agent-shell-peers-list--origin-scope)))
    (setq tabulated-list-entries
          (mapcar
           (lambda (peer)
             (let* ((buffer (map-elt peer :buffer))
                    (provider (when (buffer-live-p buffer)
                                (map-nested-elt (buffer-local-value 'agent-shell--state buffer)
                                                '(:agent-config :identifier))))
                    (exchange (agent-shell-peers-list--active-exchange peer))
                    (transport (if (agent-shell-peers--peer-mcp-available-p peer)
                                   "mcp"
                                 "manual")))
               (list peer
                     (vector (agent-shell-peers--scope-label
                              (agent-shell-peers--peer-scope peer))
                             (or (map-elt peer :alias) "")
                             (format "%s" (or provider "unknown"))
                             transport
                             (agent-shell-peers-list--status peer)
                             (number-to-string (length (map-elt peer :queue)))
                             (or (map-elt exchange :id) "")
                             (agent-shell-peers-list--deadline-text exchange)
                             (or (map-elt peer :last-failure) "")))))
           (seq-filter (lambda (peer)
                         (and scope
                              (agent-shell-peers--same-scope-p
                               scope (agent-shell-peers--peer-scope peer))))
                       agent-shell-peers--registrations)))))

(defun agent-shell-peers-list--render-history ()
  "Append recent metadata-only exchange history below the peer table."
  (let* ((scope (agent-shell-peers-list--origin-scope))
         (inhibit-read-only t)
         (rows (reverse (seq-filter
                         (lambda (entry)
                           (or (null scope)
                               (agent-shell-peers--same-scope-p
                                scope (map-elt entry :scope))))
                         agent-shell-peers--history))))
    (save-excursion
      (goto-char (point-max))
      (insert "\nRecent exchanges (metadata only, latest 50):\n")
      (if rows
          (dolist (entry rows)
            (insert (format "  %s  %-5s  %s -> %s  [%s]  %s\n"
                            (format-time-string "%H:%M:%S" (map-elt entry :timestamp))
                            (or (map-elt entry :id) "")
                            (or (map-elt entry :from) "?")
                            (or (map-elt entry :to) "?")
                            (or (map-elt entry :mode) "?")
                            (or (map-elt entry :outcome) ""))))
        (insert "  (none)\n")))))

(defun agent-shell-peers-list--peer ()
  "Return the peer on the current dashboard row."
  (or (tabulated-list-get-id) (user-error "No peer on this row")))

(defun agent-shell-peers-list-visit ()
  "Visit the selected peer shell."
  (interactive)
  (let ((peer (agent-shell-peers-list--peer)))
    (unless (agent-shell-peers--live-p peer)
      (user-error "Peer is offline"))
    (pop-to-buffer (map-elt peer :buffer))))

(defun agent-shell-peers-list-notify (text)
  "Send notification TEXT to the selected peer."
  (interactive "sMessage: ")
  (let ((peer (agent-shell-peers-list--peer))
        (origin agent-shell-peers-list--origin))
    (unless (buffer-live-p origin)
      (user-error "The originating shell is gone"))
    (with-current-buffer origin
      (agent-shell-peers-notify (map-elt peer :alias) text))
    (revert-buffer)))

(defun agent-shell-peers-list-resume ()
  "Retry the selected peer's queued delivery if not expired."
  (interactive)
  (let ((peer (agent-shell-peers-list--peer)))
    (unless (agent-shell-peers--live-p peer)
      (user-error "Peer is offline"))
    ;; Drop any expired entries before attempting delivery.
    (let ((now (float-time))
          (has-live nil))
      (dolist (item (copy-sequence (map-elt peer :queue)))
        (let ((ex (map-elt item :exchange)))
          (if (or (not (memq ex agent-shell-peers--exchanges))
                  (<= (map-elt ex :deadline) now))
              (agent-shell-peers--expire-exchange ex)
            (setq has-live t))))
      (unless has-live
        (user-error "No unexpired queued delivery for this peer")))
    (with-current-buffer (map-elt peer :buffer)
      (agent-shell-peers-resume))
    (revert-buffer)))

(defun agent-shell-peers-list-cancel ()
  "Cancel the pending exchange involving the selected peer."
  (interactive)
  (let* ((peer (agent-shell-peers-list--peer))
         (exchanges (seq-filter (lambda (entry)
                                  (or (eq peer (map-elt entry :sender))
                                      (eq peer (map-elt entry :recipient))))
                                agent-shell-peers--exchanges)))
    (unless exchanges
      (user-error "No pending exchange for this peer"))
    (let ((target (if (= (length exchanges) 1)
                      (car exchanges)
                    (let* ((choices (mapcar (lambda (entry)
                                              (cons (map-elt entry :id) entry))
                                            exchanges))
                           (id (completing-read "Cancel exchange: " choices nil t)))
                      (cdr (assoc id choices))))))
      (agent-shell-peers--close target 'cancelled)
      (revert-buffer))))

(defun agent-shell-peers-list--revert-with-history ()
  "Refresh table and history section while keeping point."
  (let ((saved-id (tabulated-list-get-id))
        (saved-pos (point)))
    (agent-shell-peers-list--refresh)
    (tabulated-list-print t)
    (agent-shell-peers-list--render-history)
    (agent-shell-peers-list--restore-point saved-id saved-pos)))

;;;###autoload
(defun agent-shell-peers-list ()
  "Display registered peer sessions and recent exchanges."
  (interactive)
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Open the peer dashboard from an agent shell"))
  (unless (map-elt agent-shell--state :peer-registration)
    (user-error "Register this shell for peer communication first"))
  (let ((origin (current-buffer))
        (buffer (get-buffer-create "*Agent Shell Peers*")))
    (with-current-buffer buffer
      (agent-shell-peers-list-mode)
      (setq agent-shell-peers-list--origin origin)
      (setq-local revert-buffer-function
                  (lambda (_ignore-auto _noconfirm)
                    (agent-shell-peers-list--revert-with-history)))
      (agent-shell-peers-list--cleanup)
      (let ((buf buffer))
        (setq agent-shell-peers-list--listener
              (lambda () (agent-shell-peers-list--schedule-refresh buf)))
        (agent-shell-peers--add-change-listener agent-shell-peers-list--listener))
      (agent-shell-peers-list--revert-with-history))
    (pop-to-buffer buffer)))

(provide 'agent-shell-peers-list)
;;; agent-shell-peers-list.el ends here
