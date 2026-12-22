;;; agent-shell-peers-mcp.el --- MCP bridge for peer sessions -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvaro Ramirez
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:
;; Local socket endpoint for the optional peer MCP transport.

;;; Code:

(require 'agent-shell-peers)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defconst agent-shell-peers-mcp--max-frame-bytes 131072
  "Maximum UTF-8 byte length of a framed socket request or response.")

(defvar-local agent-shell-peers-mcp--endpoint nil
  "Local MCP endpoint belonging to the current shell.")

(defvar agent-shell-peers-mcp-python nil
  "Absolute path to a Python interpreter with the peer MCP SDK installed.")

(defvar agent-shell-peers-mcp--active-endpoints nil
  "List of all live local MCP endpoints for cleanup on Emacs exit.")

(defun agent-shell-peers-mcp--available-p (peer)
  "Return non-nil when PEER has a connected MCP transport."
  (agent-shell-peers--peer-mcp-available-p peer))

(defun agent-shell-peers-mcp--mode-label (peer)
  "Return \"mcp\" when PEER is tool-capable, or \"manual\" otherwise."
  (if (agent-shell-peers-mcp--available-p peer) "mcp" "manual"))

(defconst agent-shell-peers-mcp--helper
  (expand-file-name "tools/agent-shell-peers/server.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Path to the stdio MCP helper.")

(defun agent-shell-peers-mcp--unique-keys-p (alist)
  "Return non-nil when ALIST has no duplicate keys."
  (and (proper-list-p alist)
       (let ((keys (mapcar #'car alist)))
         (= (length keys) (length (seq-uniq keys))))))

(defun agent-shell-peers-mcp--check-allowed-keys (alist required optional)
  "Check ALIST has unique keys, all REQUIRED keys, and only allowed keys.
Allowed keys are the union of REQUIRED and OPTIONAL."
  (and (agent-shell-peers-mcp--unique-keys-p alist)
       (seq-every-p (lambda (k) (map-contains-key alist k)) required)
       (seq-every-p (lambda (entry)
                      (or (memq (car-safe entry) required)
                          (memq (car-safe entry) optional)))
                    alist)))

(defun agent-shell-peers-mcp--dispatch (peer request)
  "Dispatch authenticated REQUEST on behalf of PEER."
  (unless (and (agent-shell-peers--live-p peer)
               (agent-shell-peers--scope-still-valid-p peer))
    (error "Peer session is no longer available"))
  (let ((operation (map-elt request 'operation))
        (arguments (map-elt request 'arguments))
        (scope (agent-shell-peers--peer-scope peer)))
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
                                                 (agent-shell-peers--same-scope-p
                                                  scope (agent-shell-peers--peer-scope item))
                                                 (agent-shell-peers--scope-still-valid-p item)
                                                 (agent-shell-peers-mcp--available-p item)))
                                          agent-shell-peers--registrations))))))
        ("ask_peer"
         (unless (and (agent-shell-peers-mcp--check-allowed-keys
                       arguments '(to message) '(mode attachments))
                      (stringp (map-elt arguments 'to))
                      (stringp (map-elt arguments 'message))
                      (or (not (map-contains-key arguments 'mode))
                          (stringp (map-elt arguments 'mode)))
                      (or (not (map-contains-key arguments 'attachments))
                          (and (listp (map-elt arguments 'attachments))
                               (seq-every-p #'agent-shell-peers-mcp--unique-keys-p
                                            (map-elt arguments 'attachments)))))
           (error "Invalid question"))
         (let ((target (agent-shell-peers--find-in-scope scope (map-elt arguments 'to))))
           (unless (agent-shell-peers-mcp--available-p target)
             (error "Peer transport is unavailable"))
           (let ((id (agent-shell-peers-ask
                      (map-elt arguments 'to)
                      (map-elt arguments 'message)
                      (map-elt arguments 'mode)
                      (map-elt arguments 'attachments))))
             (list (cons 'status "queued") (cons 'id id)))))
        ("send_message"
         (unless (and (agent-shell-peers-mcp--check-allowed-keys
                       arguments '(to message) '(attachments))
                      (stringp (map-elt arguments 'to))
                      (stringp (map-elt arguments 'message))
                      (or (not (map-contains-key arguments 'attachments))
                          (and (listp (map-elt arguments 'attachments))
                               (seq-every-p #'agent-shell-peers-mcp--unique-keys-p
                                            (map-elt arguments 'attachments)))))
           (error "Invalid notification"))
         (let ((target (agent-shell-peers--find-in-scope scope (map-elt arguments 'to))))
           (unless (agent-shell-peers-mcp--available-p target)
             (error "Peer transport is unavailable"))
           (let ((id (agent-shell-peers-notify
                      (map-elt arguments 'to)
                      (map-elt arguments 'message)
                      (map-elt arguments 'attachments))))
             (list (cons 'status "queued") (cons 'id id)))))
        ("reply_peer"
         (unless (and (agent-shell-peers-mcp--check-allowed-keys
                       arguments '(id message) '(continue_discussion step))
                      (stringp (map-elt arguments 'id))
                      (stringp (map-elt arguments 'message))
                      (equal (map-elt (map-elt agent-shell--state :peer-turn) :id)
                             (map-elt arguments 'id)))
           (error "Reply must belong to the active peer turn"))
         (let ((continue (eq (map-elt arguments 'continue_discussion) t))
               (step (map-elt arguments 'step)))
           (when (and (map-contains-key arguments 'continue_discussion)
                      (not (memq (map-elt arguments 'continue_discussion) '(t :false))))
             (error "continue_discussion must be a boolean"))
           (when (and (map-contains-key arguments 'step)
                      (not (null step))
                      (not (integerp step)))
             (error "step must be an integer"))
           (agent-shell-peers-reply
            (map-elt arguments 'id)
            (map-elt arguments 'message)
            continue
            step)
           (list (cons 'status "reply_queued") (cons 'id (map-elt arguments 'id)))))
        (_ (error "Unknown peer operation"))))))

(defun agent-shell-peers-mcp--filter (process chunk)
  "Collect and handle a bounded request CHUNK on PROCESS."
  (let ((data (concat (or (process-get process :data) "") chunk)))
    (cond
     ((process-get process :registered) (delete-process process))
     ((> (string-bytes data) agent-shell-peers-mcp--max-frame-bytes)
      (delete-process process))
     ((string-search "\n" data)
      (let* ((line-end (string-search "\n" data))
             (frame (substring data 0 line-end))
             (trailing (substring data (1+ line-end)))
             (response
              (condition-case nil
                  (progn
                    (unless (string-empty-p trailing)
                      (error "Unexpected trailing data"))
                    (let* ((request (json-parse-string
                                     frame
                                     :object-type 'alist :array-type 'list
                                     :null-object nil :false-object :false))
                           (endpoint (process-get process :endpoint)))
                      (unless (and (agent-shell-peers-mcp--check-allowed-keys
                                    request '(credential operation arguments) nil)
                                   (stringp (map-elt request 'credential))
                                   (equal (map-elt request 'credential)
                                          (map-elt endpoint :credential))
                                   (stringp (map-elt request 'operation))
                                   (listp (map-elt request 'arguments)))
                        (error "Invalid request"))
                      (if (equal (map-elt request 'operation) "ready")
                          (progn
                            (unless (null (map-elt request 'arguments))
                              (error "Invalid request"))
                            (when (process-live-p (map-elt endpoint :ready-client))
                              (error "Peer transport is already connected"))
                            (process-put process :registered t)
                            (map-put! endpoint :ready-client process)
                            (map-put! endpoint :connected t)
                            (when-let* ((timer (process-get process :timeout)))
                              (cancel-timer timer))
                            (agent-shell-peers--notify-change)
                            '((status . "ready")))
                        (agent-shell-peers-mcp--dispatch (map-elt endpoint :peer) request))))
                (error '((error . "Peer request rejected"))))))
        (process-send-string process (concat (json-serialize response) "\n"))
        (unless (process-get process :registered)
          (delete-process process))))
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
                            (cancel-timer timer))
                          (when-let* ((endpoint (process-get connection :endpoint))
                                      ((eq connection (map-elt endpoint :ready-client))))
                            (map-put! endpoint :connected nil)
                            (map-put! endpoint :ready-client nil)
                            (agent-shell-peers--notify-change))))
  (map-put! (process-get server :endpoint) :clients
            (cons client (seq-filter #'process-live-p
                                     (map-elt (process-get server :endpoint) :clients))))
  (set-process-filter client #'agent-shell-peers-mcp--filter))

(defun agent-shell-peers-mcp--teardown-endpoint (endpoint)
  "Stop processes and remove temporary directory belonging to ENDPOINT."
  (when endpoint
    (setq agent-shell-peers-mcp--active-endpoints
          (delq endpoint agent-shell-peers-mcp--active-endpoints))
    (dolist (client (map-elt endpoint :clients))
      (when-let* ((timer (process-get client :timeout)))
        (cancel-timer timer))
      (when (process-live-p client)
        (delete-process client)))
    (when (process-live-p (map-elt endpoint :server))
      (delete-process (map-elt endpoint :server)))
    (when-let* ((directory (map-elt endpoint :directory))
                ((file-directory-p directory)))
      (condition-case nil
          (delete-directory directory t)
        (error nil)))))

(defun agent-shell-peers-mcp--cleanup-all ()
  "Clean up all active peer MCP endpoints on Emacs exit."
  (dolist (endpoint (copy-sequence agent-shell-peers-mcp--active-endpoints))
    (agent-shell-peers-mcp--teardown-endpoint endpoint)))

(defun agent-shell-peers-mcp-stop ()
  "Stop this shell's local MCP endpoint."
  (interactive)
  (when-let* ((endpoint agent-shell-peers-mcp--endpoint))
    (setq agent-shell-peers-mcp--endpoint nil)
    (remove-hook 'kill-buffer-hook #'agent-shell-peers-mcp-stop t)
    (remove-hook 'agent-shell-peers-unregister-hook #'agent-shell-peers-mcp-stop t)
    (remove-hook 'agent-shell-peers-register-hook #'agent-shell-peers-mcp--bind t)
    (agent-shell-peers-mcp--teardown-endpoint endpoint)
    (agent-shell-peers--notify-change)))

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
  (unless (derived-mode-p 'agent-shell-mode)
    (user-error "Start the endpoint in an agent shell"))
  (let ((peer (map-elt agent-shell--state :peer-registration)))
    (when (and peer (not (agent-shell-peers--live-p peer)))
      (user-error "Peer registration is stale"))
    (let* ((credential (agent-shell-peers-mcp--credential))
           (directory (make-temp-file "agent-shell-peer-" t))
           (socket (expand-file-name "socket" directory))
           (credential-file (expand-file-name "credential" directory))
           (endpoint (list (cons :peer peer) (cons :directory directory)
                           (cons :socket socket) (cons :credential credential)
                           (cons :credential-file credential-file) (cons :server nil)
                           (cons :clients nil) (cons :connected nil)
                           (cons :ready-client nil))))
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
            (push endpoint agent-shell-peers-mcp--active-endpoints)
            (add-hook 'kill-buffer-hook #'agent-shell-peers-mcp-stop nil t)
            (add-hook 'agent-shell-peers-unregister-hook #'agent-shell-peers-mcp-stop nil t)
            (add-hook 'agent-shell-peers-register-hook #'agent-shell-peers-mcp--bind nil t)
            (list (cons :socket socket) (cons :credential-file credential-file)))
        (error
         (delete-directory directory t)
         (signal (car err) (cdr err)))))))

(defun agent-shell-peers-mcp--bind ()
  "Bind the current endpoint to the newly registered peer."
  (when agent-shell-peers-mcp--endpoint
    (map-put! agent-shell-peers-mcp--endpoint :peer
              (map-elt agent-shell--state :peer-registration))
    (agent-shell-peers--notify-change)))

(defun agent-shell-peers-mcp--helper-args ()
  "Return helper arguments for the current shell's endpoint."
  ;; Always rotate credentials if a previous endpoint belongs to a stale peer.
  (when (and agent-shell-peers-mcp--endpoint
             (map-elt agent-shell-peers-mcp--endpoint :peer)
             (not (agent-shell-peers--live-p
                   (map-elt agent-shell-peers-mcp--endpoint :peer))))
    (agent-shell-peers-mcp-stop))
  (unless agent-shell-peers-mcp--endpoint
    (agent-shell-peers-mcp-start))
  (list agent-shell-peers-mcp--helper
        "--socket" (map-elt agent-shell-peers-mcp--endpoint :socket)
        "--credential-file" (map-elt agent-shell-peers-mcp--endpoint :credential-file)))

(defun agent-shell-peers-mcp-config (config)
  "Return a copy of CONFIG with the peer MCP transport added."
  (unless (and (stringp agent-shell-peers-mcp-python)
               (file-name-absolute-p agent-shell-peers-mcp-python)
               (file-executable-p agent-shell-peers-mcp-python)
               (file-readable-p agent-shell-peers-mcp--helper))
    (user-error "Set agent-shell-peers-mcp-python to the MCP virtualenv Python"))
  (let* ((result (copy-tree config))
         (existing (copy-tree (or (map-elt config :mcp-servers) agent-shell-mcp-servers)))
         (peer-server `((name . "agent-shell-peers")
                        (command . ,agent-shell-peers-mcp-python)
                        (args . ,(lambda () (agent-shell-peers-mcp--helper-args))))))
    (when (seq-some (lambda (server) (equal (map-elt server 'name) "agent-shell-peers")) existing)
      (user-error "An MCP server named agent-shell-peers already exists"))
    (setf (map-elt result :mcp-servers) (append existing (list peer-server)))
    result))

(defun agent-shell-peers-start (alias &optional session-id group)
  "Start an agent shell and register it for peer communication as ALIAS.
Optional SESSION-ID resumes or loads an existing session.  Optional GROUP
enrolls the session in a named group from `agent-shell-peers-groups'."
  (interactive
   (list (read-string "Peer name: ")
         nil
         (when agent-shell-peers-groups
           (let ((choice (completing-read
                          "Group (empty for current project): "
                          (cons "" (mapcar #'car agent-shell-peers-groups))
                          nil t)))
             (unless (string-empty-p choice) choice)))))
  (let* ((config (agent-shell-peers-mcp-config (agent-shell-select-config)))
         (buffer (if session-id
                     (agent-shell-start :config config :session-id session-id)
                   (agent-shell-start :config config))))
    (with-current-buffer buffer
      (if (agent-shell-initialized-p)
          (agent-shell-peers-register alias group)
        (let (subscription)
          (setq subscription
                (agent-shell-subscribe-to
                 :shell-buffer buffer :event 'init-finished
                 :on-event (lambda (_event)
                             (agent-shell-unsubscribe :subscription subscription)
                             (agent-shell-peers-register alias group)))))))
    buffer))

(add-hook 'kill-emacs-hook #'agent-shell-peers-mcp--cleanup-all)

(provide 'agent-shell-peers-mcp)
;;; agent-shell-peers-mcp.el ends here
