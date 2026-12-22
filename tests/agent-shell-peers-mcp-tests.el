;;; agent-shell-peers-mcp-tests.el --- MCP endpoint tests -*- lexical-binding: t; -*-

(require 'ert)
(require 'agent-shell-peers-mcp)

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
            (setq endpoint (agent-shell-peers-mcp-start))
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

(provide 'agent-shell-peers-mcp-tests)
;;; agent-shell-peers-mcp-tests.el ends here
