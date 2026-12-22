;;; agent-shell-peers-list.el --- Peer communication dashboard -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Inspect and manage registered local peer sessions.

;;; Code:

(require 'agent-shell-peers)
(require 'tabulated-list)

(defvar-local agent-shell-peers-list--origin nil
  "Shell buffer from which the dashboard was opened.")

(defvar agent-shell-peers-list-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "RET") #'agent-shell-peers-list-visit)
    (define-key map (kbd "n") #'agent-shell-peers-list-notify)
    (define-key map (kbd "r") #'agent-shell-peers-list-resume)
    (define-key map (kbd "c") #'agent-shell-peers-list-cancel)
    map)
  "Keymap for peer dashboard buffers.")

(define-derived-mode agent-shell-peers-list-mode tabulated-list-mode "Agent Peers"
  "Display the state of registered peer sessions."
  (setq tabulated-list-format
        [("Peer" 20 t) ("Provider" 16 t) ("Status" 22 t) ("Queued" 8 t) ("Session" 38 t)])
  (setq tabulated-list-padding 2)
  (add-hook 'tabulated-list-revert-hook #'agent-shell-peers-list--refresh nil t)
  (tabulated-list-init-header))

(defun agent-shell-peers-list--status (peer)
  "Return a status string for PEER."
  (if (not (agent-shell-peers--live-p peer))
      "Offline"
    (with-current-buffer (map-elt peer :buffer)
      (cond ((agent-shell--permission-pending-p) "Awaiting permission")
            ((shell-maker-busy) "Working")
            ((agent-shell-peers--ready-p peer) "Ready")
            (t "Waiting for input")))))

(defun agent-shell-peers-list--refresh ()
  "Refresh rows for registered peers."
  (let* ((origin (and (buffer-live-p agent-shell-peers-list--origin)
                      (buffer-local-value 'agent-shell--state agent-shell-peers-list--origin)))
         (root (map-nested-elt origin '(:peer-registration :root))))
    (setq tabulated-list-entries
        (mapcar
         (lambda (peer)
           (let* ((buffer (map-elt peer :buffer))
                  (provider (when (buffer-live-p buffer)
                              (map-nested-elt (buffer-local-value 'agent-shell--state buffer)
                                              '(:agent-config :identifier)))))
             (list peer (vector (map-elt peer :alias) (format "%s" (or provider "unknown"))
                                (agent-shell-peers-list--status peer)
                                (number-to-string (length (map-elt peer :queue)))
                                (or (map-elt peer :session-id) "")))))
         (seq-filter (lambda (peer) (and root (equal root (map-elt peer :root))))
                     agent-shell-peers--registrations)))))

(defun agent-shell-peers-list--peer ()
  "Return the peer on the current dashboard row."
  (or (tabulated-list-get-id) (user-error "No peer on this row")))

(defun agent-shell-peers-list-visit ()
  "Visit the selected peer shell."
  (interactive)
  (let ((peer (agent-shell-peers-list--peer)))
    (unless (agent-shell-peers--live-p peer) (user-error "Peer is offline"))
    (pop-to-buffer (map-elt peer :buffer))))

(defun agent-shell-peers-list-notify (text)
  "Send notification TEXT to the selected peer."
  (interactive "sMessage: ")
  (let ((peer (agent-shell-peers-list--peer))
        (origin agent-shell-peers-list--origin))
    (unless (buffer-live-p origin) (user-error "The originating shell is gone"))
    (with-current-buffer origin
      (agent-shell-peers-notify (map-elt peer :alias) text))
    (revert-buffer)))

(defun agent-shell-peers-list-resume ()
  "Retry the selected peer's queued delivery."
  (interactive)
  (let ((peer (agent-shell-peers-list--peer)))
    (unless (agent-shell-peers--live-p peer) (user-error "Peer is offline"))
    (with-current-buffer (map-elt peer :buffer) (agent-shell-peers-resume))
    (revert-buffer)))

(defun agent-shell-peers-list-cancel ()
  "Cancel a pending exchange involving the selected peer."
  (interactive)
  (let* ((peer (agent-shell-peers-list--peer))
         (exchanges (seq-filter (lambda (entry)
                                  (or (eq peer (map-elt entry :sender))
                                      (eq peer (map-elt entry :recipient))))
                                agent-shell-peers--exchanges)))
    (unless exchanges (user-error "No pending exchange for this peer"))
    (let* ((choices (mapcar (lambda (entry) (cons (map-elt entry :id) entry)) exchanges))
           (id (completing-read "Cancel exchange: " choices nil t)))
      (agent-shell-peers--close (cdr (assoc id choices)))
      (revert-buffer))))

;;;###autoload
(defun agent-shell-peers-list ()
  "Display registered peer sessions."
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
      (agent-shell-peers-list--refresh)
      (tabulated-list-print t))
    (pop-to-buffer buffer)))

(provide 'agent-shell-peers-list)
;;; agent-shell-peers-list.el ends here
