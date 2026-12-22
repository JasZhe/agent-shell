# Agent Shell peer MCP transport

This helper exposes peer tools over MCP stdio and forwards requests to a
local Agent Shell Unix socket. It requires Python 3.11 or later.

Create an environment and install the pinned SDK from this directory:

```sh
python3 -m venv .venv
.venv/bin/python -m pip install -r requirements.txt
```

Run the transport tests with:

```sh
.venv/bin/python -m unittest discover -p 'test_*.py'
```

Configure the Python interpreter in Emacs and start an opted-in session:

```elisp
(require 'agent-shell-peers-mcp)
(setq agent-shell-peers-mcp-python "/absolute/path/to/.venv/bin/python")
;; Run M-x agent-shell-peers-start and provide a unique peer name.
```

Start another opted-in session in the same project to exchange questions.
The helper receives its socket and credential-file paths from Agent Shell.
The implementation is still under development. Live Codex-to-Claude
communication and recovery when a helper exits have not yet been verified.
