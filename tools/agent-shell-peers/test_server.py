"""Tests for the Agent Shell MCP peer transport."""

import asyncio
import importlib.util
import json
import os
import sys
import tempfile
import unittest
from pathlib import Path

from mcp import ClientSession, StdioServerParameters
from mcp.client.stdio import stdio_client

SCRIPT = Path(__file__).with_name("server.py")
SPEC = importlib.util.spec_from_file_location("peer_server", SCRIPT)
peer_server = importlib.util.module_from_spec(SPEC)
SPEC.loader.exec_module(peer_server)


class PeerTransportTests(unittest.IsolatedAsyncioTestCase):
    async def test_mcp_tools_relay_requests_to_local_socket(self):
        with tempfile.TemporaryDirectory(prefix="asp-") as directory:
            socket_path = os.path.join(directory, "peer.sock")
            credential = Path(directory, "credential")
            credential.write_text("example-token", encoding="utf-8")
            requests = []

            async def handle(reader, writer):
                request = json.loads(await reader.readline())
                requests.append(request)
                if request["operation"] == "ready":
                    writer.write(b'{"status":"ready"}\n')
                    await writer.drain()
                    await reader.read()
                    writer.close()
                    await writer.wait_closed()
                    return
                writer.write(json.dumps({"status": "queued", "id": "q1"}).encode() + b"\n")
                await writer.drain()
                writer.close()
                await writer.wait_closed()

            listener = await asyncio.start_unix_server(handle, socket_path)
            params = StdioServerParameters(
                command=sys.executable,
                args=[str(SCRIPT), "--socket", socket_path, "--credential-file", str(credential)],
            )
            try:
                async with stdio_client(params) as (reader, writer):
                    async with ClientSession(reader, writer) as session:
                        await session.initialize()
                        tools = await session.list_tools()
                        self.assertEqual(
                            {tool.name for tool in tools.tools},
                            {"list_peers", "ask_peer", "reply_peer", "send_message"},
                        )
                        for name, args in [
                            ("list_peers", {}),
                            ("ask_peer", {"to": "reviewer", "message": "hello"}),
                            (
                                "ask_peer",
                                {
                                    "to": "reviewer",
                                    "message": "let's talk",
                                    "mode": "discuss",
                                    "attachments": [{"type": "file_ref", "path": "a.py", "start_line": 1, "end_line": 3}],
                                },
                            ),
                            ("send_message", {"to": "reviewer", "message": "status"}),
                            ("reply_peer", {"id": "q1", "message": "done"}),
                            (
                                "reply_peer",
                                {"id": "q1", "message": "next", "continue_discussion": True, "step": 1},
                            ),
                        ]:
                            result = await session.call_tool(name, args)
                            self.assertFalse(result.is_error)
                self.assertEqual(
                    [item["operation"] for item in requests],
                    ["ready", "list_peers", "ask_peer", "ask_peer", "send_message", "reply_peer", "reply_peer"],
                )
                self.assertTrue(all(item["credential"] == "example-token" for item in requests))
                self.assertEqual(requests[2]["arguments"], {"to": "reviewer", "message": "hello"})
                self.assertEqual(requests[3]["arguments"]["mode"], "discuss")
                self.assertEqual(requests[6]["arguments"]["continue_discussion"], True)
                self.assertEqual(requests[6]["arguments"]["step"], 1)
            finally:
                listener.close()
                await listener.wait_closed()

    async def test_oversized_request_fails_before_connecting(self):
        with tempfile.TemporaryDirectory(prefix="asp-") as directory:
            credential = Path(directory, "credential")
            credential.write_text("token", encoding="utf-8")
            with self.assertRaisesRegex(ValueError, "too large"):
                peer_server.request_peer_service(
                    "unused", str(credential), "ask_peer", {"message": "a" * 140000}
                )


if __name__ == "__main__":
    unittest.main()
