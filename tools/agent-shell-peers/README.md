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

The Emacs socket service and session configuration are still under
development. The helper requires a socket path and a credential file
created by that service.
