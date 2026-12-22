;;; agent-shell-peers-mcp.el --- MCP bridge for peer sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Local socket endpoint for the optional peer MCP transport.

;;; Code:

(require 'agent-shell-peers)
(require 'json)

(defvar-local agent-shell-peers-mcp--endpoint nil
  "Local MCP endpoint belonging to the current shell.")

(defun agent-shell-peers-mcp--dispatch (peer request)
  "Dispatch authenticated REQUEST on behalf of PEER."
  (unless (agent-shell-peers--live-p peer)
    (error "Peer session is no longer available"))
  (let ((operation (map-elt request 'operation))
        (arguments (map-elt request 'arguments)))
    (with-current-buffer (map-elt peer :buffer)
      (pcase operation
        ("list_peers"
         (unless (null arguments) (error "Unexpected arguments"))
         (list (cons 'peers
                     (vconcat
                      (mapcar (lambda (item)
                                (list (cons 'name (map-elt item :alias))
                                      (cons 'provider
                                            (format "%s" (map-nested-elt
                                                           (buffer-local-value 'agent-shell--state
                                                                               (map-elt item :buffer))
                                                           '(:agent-config :identifier))))))
                              (seq-filter (lambda (item)
                                            (and (not (eq item peer))
                                                 (equal (map-elt item :root) (map-elt peer :root))
                                                 (agent-shell-peers--live-p item)))
                                          agent-shell-peers--registrations))))))
        ("ask_peer"
         (unless (and (= (length arguments) 2)
                      (stringp (map-elt arguments 'to))
                      (stringp (map-elt arguments 'message)))
           (error "Invalid question"))
         (agent-shell-peers-ask (map-elt arguments 'to) (map-elt arguments 'message))
         (list (cons 'status "queued")
               (cons 'id (map-elt (car agent-shell-peers--exchanges) :id))))
        ("reply_peer"
         (unless (and (= (length arguments) 2)
                      (stringp (map-elt arguments 'id))
                      (stringp (map-elt arguments 'message))
                      (equal (map-elt (map-elt agent-shell--state :peer-turn) :id)
                             (map-elt arguments 'id)))
           (error "Reply must belong to the active peer turn"))
         (agent-shell-peers-reply (map-elt arguments 'id) (map-elt arguments 'message))
         (list (cons 'status "reply_queued") (cons 'id (map-elt arguments 'id))))
        (_ (error "Unknown peer operation"))))))

(defun agent-shell-peers-mcp--filter (process chunk)
  "Collect and handle a bounded request CHUNK on PROCESS."
  (let ((data (concat (or (process-get process :data) "") chunk)))
    (cond
     ((> (string-bytes data) 65536) (delete-process process))
     ((string-search "\n" data)
      (let ((response
             (condition-case nil
                 (let* ((request (json-parse-string (string-trim-right data)
                                                    :object-type 'alist :array-type 'list))
                        (endpoint (process-get process :endpoint)))
                   (unless (and (proper-list-p request)
                                (= (length request) 3)
                                (seq-every-p (lambda (key) (map-contains-key request key))
                                             '(credential operation arguments))
                                (equal (map-elt request 'credential) (map-elt endpoint :credential))
                                (stringp (map-elt request 'operation))
                                (listp (map-elt request 'arguments)))
                     (error "Invalid request"))
                   (agent-shell-peers-mcp--dispatch (map-elt endpoint :peer) request))
               (error '((error . "Peer request rejected"))))))
        (process-send-string process (concat (json-serialize response) "\n"))
        (delete-process process)))
     (t (process-put process :data data)))))

(defun agent-shell-peers-mcp--accept (server client _message)
  "Initialize CLIENT accepted by SERVER."
  (set-process-query-on-exit-flag client nil)
  (set-process-coding-system client 'utf-8-unix 'utf-8-unix)
  (process-put client :endpoint (process-get server :endpoint))
  (process-put client :timeout
               (run-at-time 5 nil (lambda (connection)
                                    (when (process-live-p connection)
                                      (delete-process connection)))
                            client))
  (set-process-sentinel client
                        (lambda (connection _event)
                          (when-let* ((timer (process-get connection :timeout)))
                            (cancel-timer timer))))
  (map-put! (process-get server :endpoint) :clients
            (cons client (seq-filter #'process-live-p
                                     (map-elt (process-get server :endpoint) :clients))))
  (set-process-filter client #'agent-shell-peers-mcp--filter))

(defun agent-shell-peers-mcp-stop ()
  "Stop this shell's local MCP endpoint."
  (interactive)
  (when-let* ((endpoint agent-shell-peers-mcp--endpoint))
    (setq agent-shell-peers-mcp--endpoint nil)
    (remove-hook 'kill-buffer-hook #'agent-shell-peers-mcp-stop t)
    (remove-hook 'agent-shell-peers-unregister-hook #'agent-shell-peers-mcp-stop t)
    (dolist (client (map-elt endpoint :clients))
      (when (process-live-p client) (delete-process client)))
    (when (process-live-p (map-elt endpoint :server))
      (delete-process (map-elt endpoint :server)))
    (when-let* ((directory (map-elt endpoint :directory)))
      (delete-directory directory t))))

(defun agent-shell-peers-mcp--credential ()
  "Generate a credential from the operating system random source."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (unless (and (zerop (call-process "head" nil t nil "-c" "32" "/dev/urandom"))
                 (= (buffer-size) 32))
      (error "Could not generate a peer credential"))
    (secure-hash 'sha256 (current-buffer))))

(defun agent-shell-peers-mcp-start ()
  "Start the local MCP endpoint for this registered shell.

Return an alist with `:socket' and `:credential-file' paths."
  (interactive)
  (when agent-shell-peers-mcp--endpoint
    (user-error "Peer MCP endpoint is already running"))
  (let ((peer (map-elt agent-shell--state :peer-registration)))
    (unless (and peer (agent-shell-peers--live-p peer))
      (user-error "Register this shell first"))
    (let* ((credential (agent-shell-peers-mcp--credential))
           (directory (make-temp-file "agent-shell-peer-" t))
           (socket (expand-file-name "socket" directory))
           (credential-file (expand-file-name "credential" directory))
           (endpoint (list (cons :peer peer) (cons :directory directory)
                           (cons :socket socket) (cons :credential credential)
                           (cons :credential-file credential-file) (cons :server nil)
                           (cons :clients nil))))
      (condition-case err
          (progn
            (set-file-modes directory #o700)
            (with-temp-file credential-file (insert credential))
            (set-file-modes credential-file #o600)
            (map-put! endpoint :server
                      (make-network-process :name "agent-shell-peer" :family 'local
                                            :service socket :server t :noquery t
                                            :log #'agent-shell-peers-mcp--accept))
            (process-put (map-elt endpoint :server) :endpoint endpoint)
            (setq agent-shell-peers-mcp--endpoint endpoint)
            (add-hook 'kill-buffer-hook #'agent-shell-peers-mcp-stop nil t)
            (add-hook 'agent-shell-peers-unregister-hook #'agent-shell-peers-mcp-stop nil t)
            (list (cons :socket socket) (cons :credential-file credential-file)))
        (error
         (delete-directory directory t)
         (signal (car err) (cdr err)))))))

(provide 'agent-shell-peers-mcp)
;;; agent-shell-peers-mcp.el ends here
