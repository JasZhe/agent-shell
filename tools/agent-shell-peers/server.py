"""MCP transport for Agent Shell's local peer service."""

import argparse
import asyncio
import json
import socket
from pathlib import Path

from mcp.server import MCPServer

MAX_FRAME_BYTES = 65536


def request_peer_service(socket_path: str, credential_path: str, operation: str, arguments: dict) -> dict:
    """Send one bounded request to the local Emacs service."""
    credential = Path(credential_path).read_text(encoding="utf-8").strip()
    if not credential or len(credential) > 256:
        raise ValueError("Invalid peer service credential")
    request = json.dumps(
        {"credential": credential, "operation": operation, "arguments": arguments},
        ensure_ascii=False,
        separators=(",", ":"),
    ).encode("utf-8") + b"\n"
    if len(request) > MAX_FRAME_BYTES:
        raise ValueError("Peer request is too large")
    with socket.socket(socket.AF_UNIX, socket.SOCK_STREAM) as connection:
        connection.settimeout(5)
        connection.connect(socket_path)
        connection.sendall(request)
        with connection.makefile("rb") as stream:
            response = stream.readline(MAX_FRAME_BYTES + 1)
    if len(response) > MAX_FRAME_BYTES or not response.endswith(b"\n"):
        raise ValueError("Invalid peer service response")
    value = json.loads(response.decode("utf-8"))
    if not isinstance(value, dict):
        raise ValueError("Invalid peer service response")
    if value.get("error"):
        raise ValueError(str(value["error"]))
    return value


def make_server(socket_path: str, credential_path: str) -> MCPServer:
    """Create the MCP server associated with one registered session."""
    server = MCPServer("agent-shell-peers")

    async def call(operation: str, arguments: dict) -> dict:
        return await asyncio.to_thread(
            request_peer_service, socket_path, credential_path, operation, arguments
        )

    @server.tool()
    async def list_peers() -> dict:
        """List peers available to this session."""
        return await call("list_peers", {})

    @server.tool()
    async def ask_peer(to: str, message: str) -> dict:
        """Queue a question for a named peer."""
        return await call("ask_peer", {"to": to, "message": message})

    @server.tool()
    async def reply_peer(id: str, message: str) -> dict:
        """Reply to a question received from another peer."""
        return await call("reply_peer", {"id": id, "message": message})

    return server


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--socket", required=True)
    parser.add_argument("--credential-file", required=True)
    args = parser.parse_args()
    request_peer_service(args.socket, args.credential_file, "ready", {})
    make_server(args.socket, args.credential_file).run(transport="stdio")
