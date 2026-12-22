;;; agent-shell-peers-mcp-tests.el --- MCP endpoint tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-peers-mcp)

(defun agent-shell-peers-mcp-tests--start ()
  "Start an endpoint, skipping when the sandbox prohibits local sockets."
  (condition-case err
      (agent-shell-peers-mcp-start)
    (file-error
     (if (string-match-p "Operation not permitted" (error-message-string err))
         (ert-skip "Sandbox prohibits local socket binding")
       (signal (car err) (cdr err))))))

(ert-deftest agent-shell-peers-mcp-config-preserves-existing-servers-test ()
  "Adding the peer transport preserves and does not mutate CONFIG."
  (let* ((agent-shell-peers-mcp-python (or (executable-find "python3") "/usr/bin/python3"))
         (agent-shell-mcp-servers '(((name . "global") (command . "global-command"))))
         (config '((:identifier . cursor)))
         (copy (agent-shell-peers-mcp-config config)))
    (should-not (map-elt config :mcp-servers))
    (should (equal (map-elt (car (map-elt copy :mcp-servers)) 'name) "global"))
    (should (equal (map-elt (cadr (map-elt copy :mcp-servers)) 'name) "agent-shell-peers"))))

(ert-deftest agent-shell-peers-mcp-dispatch-enforces-active-reply-test ()
  "A reply without the matching active peer turn is rejected."
  (with-temp-buffer
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (peer `((:buffer . ,(current-buffer)) (:client . client) (:session-id . "s"))))
      (map-put! agent-shell--state :session '((:id . "s")))
      (map-put! agent-shell--state :client 'client)
      (map-put! agent-shell--state :peer-registration peer)
      (should-error (agent-shell-peers-mcp--dispatch
                     peer '((operation . "reply_peer")
                            (arguments (id . "q1") (message . "yes"))))))))

(ert-deftest agent-shell-peers-mcp-duplicate-keys-rejected-test ()
  "Request validation rejects duplicate JSON keys and unknown arguments."
  (should-not (agent-shell-peers-mcp--check-allowed-keys
               '((to . "a") (to . "b") (message . "hi"))
               '(to message) nil))
  (should-not (agent-shell-peers-mcp--check-allowed-keys
               '((to . "a") (message . "hi") (extra . 1))
               '(to message) '(mode)))
  (should (agent-shell-peers-mcp--check-allowed-keys
           '((to . "a") (message . "hi") (mode . "review"))
           '(to message) '(mode attachments))))

(ert-deftest agent-shell-peers-mcp-socket-authentication-test ()
  "The local endpoint rejects an incorrect credential and cleans up."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
           (agent-shell-peers--registrations nil)
           (agent-shell-peers--exchanges nil)
           (agent-shell-peers-mcp--endpoint nil)
           endpoint client response)
      (map-put! agent-shell--state :session '((:id . "s")))
      (map-put! agent-shell--state :client 'client)
      (map-put! agent-shell--state :init-finished t)
      (unwind-protect
          (progn
            (agent-shell-peers-register "test")
            (setq endpoint (agent-shell-peers-mcp-tests--start))
            (setq client (make-network-process
                          :name "peer-test" :family 'local :service (map-elt endpoint :socket)
                          :noquery t :filter (lambda (_process chunk)
                                              (setq response (concat response chunk)))))
            (process-send-string client
                                 "{\"credential\":\"wrong\",\"operation\":\"list_peers\",\"arguments\":{}}\n")
            (let ((deadline (+ (float-time) 3)))
              (while (and (not response) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (equal (map-elt (json-parse-string response :object-type 'alist) 'error)
                           "Peer request rejected"))
            (setq response nil)
            (setq client (make-network-process
                          :name "peer-test-valid" :family 'local :service (map-elt endpoint :socket)
                          :noquery t :filter (lambda (_process chunk)
                                              (setq response (concat response chunk)))))
            (process-send-string
             client (concat (json-serialize
                             `((credential . ,(map-elt agent-shell-peers-mcp--endpoint :credential))
                               (operation . "list_peers") (arguments . ,(make-hash-table))))
                            "\n"))
            (let ((deadline (+ (float-time) 3)))
              (while (and (not response) (< (float-time) deadline))
                (accept-process-output nil 0.05)))
            (should (equal (map-elt (json-parse-string response :object-type 'alist) 'peers) [])))
        (when (and client (process-live-p client)) (delete-process client))
        (agent-shell-peers-unregister)
        (when endpoint (should-not (file-exists-p (map-elt endpoint :socket))))))))

(ert-deftest agent-shell-peers-mcp-binds-after-registration-test ()
  "A session-start endpoint becomes usable after the peer registers."
  (with-temp-buffer
    (setq major-mode 'agent-shell-mode)
    (let ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
          (agent-shell-peers--registrations nil)
          (agent-shell-peers-mcp--endpoint nil))
      (map-put! agent-shell--state :session '((:id . "s")))
      (map-put! agent-shell--state :client 'client)
      (map-put! agent-shell--state :init-finished t)
      (unwind-protect
          (progn
            (agent-shell-peers-mcp-tests--start)
            (should-not (map-elt agent-shell-peers-mcp--endpoint :peer))
            (agent-shell-peers-register "test")
            (should (eq (map-elt agent-shell-peers-mcp--endpoint :peer)
                        (map-elt agent-shell--state :peer-registration))))
        (agent-shell-peers-unregister)
        (agent-shell-peers-mcp-stop)))))

(ert-deftest agent-shell-peers-mcp-sdk-roundtrip-test ()
  "The official MCP client can list peers through the helper and Emacs."
  (let ((python (getenv "AGENT_SHELL_MCP_PYTHON")))
    (skip-unless (and python (file-executable-p python)))
    (with-temp-buffer
      (setq major-mode 'agent-shell-mode)
      (let* ((agent-shell--state (agent-shell--make-state :buffer (current-buffer)))
             (agent-shell-peers--registrations nil)
             (agent-shell-peers--exchanges nil)
             (agent-shell-peers-mcp--endpoint nil)
             (output (generate-new-buffer " *peer-mcp-test*"))
             endpoint process)
        (map-put! agent-shell--state :session '((:id . "s")))
        (map-put! agent-shell--state :client 'client)
        (map-put! agent-shell--state :init-finished t)
        (unwind-protect
            (progn
              (agent-shell-peers-register "test")
              (setq endpoint (agent-shell-peers-mcp-tests--start))
              (setq process
                    (make-process
                     :name "peer-mcp-test" :buffer output :noquery t
                     :command
                     (list python "-c"
                           (concat "import asyncio,sys\n"
                                   "from mcp import ClientSession,StdioServerParameters\n"
                                   "from mcp.client.stdio import stdio_client\n"
                                   "async def main():\n"
                                   " p=StdioServerParameters(command=sys.executable,args=[sys.argv[1],'--socket',sys.argv[2],'--credential-file',sys.argv[3]])\n"
                                   " async with stdio_client(p) as (r,w):\n"
                                   "  async with ClientSession(r,w) as s:\n"
                                   "   await s.initialize()\n"
                                   "   result=await s.call_tool('list_peers',{})\n"
                                   "   assert not result.is_error, result\n"
                                   "   await asyncio.sleep(0.2)\n"
                                   "asyncio.run(main())\n")
                           (expand-file-name "tools/agent-shell-peers/server.py" default-directory)
                           (map-elt endpoint :socket) (map-elt endpoint :credential-file))))
              (let ((deadline (+ (float-time) 10)))
                (while (and (process-live-p process)
                            (not (map-elt agent-shell-peers-mcp--endpoint :connected))
                            (< (float-time) deadline))
                  (accept-process-output nil 0.05))
                (should (map-elt agent-shell-peers-mcp--endpoint :connected))
                (while (and (process-live-p process) (< (float-time) deadline))
                  (accept-process-output nil 0.05))
                (while (and (map-elt agent-shell-peers-mcp--endpoint :connected)
                            (< (float-time) deadline))
                  (accept-process-output nil 0.05)))
              (should-not (process-live-p process))
              (should-not (map-elt agent-shell-peers-mcp--endpoint :connected))
              (unless (zerop (process-exit-status process))
                (error "MCP client failed: %s" (with-current-buffer output (buffer-string)))))
          (when (and process (process-live-p process)) (delete-process process))
          (agent-shell-peers-unregister)
          (kill-buffer output))))))

(provide 'agent-shell-peers-mcp-tests)
;;; agent-shell-peers-mcp-tests.el ends here
