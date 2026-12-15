"""Offline tests for the Breakout MCP check, using a loopback fixture."""

import base64
import json
import struct
import subprocess
import sys
import tempfile
import threading
import unittest
import zlib
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path

from check_breakout_mcp import CLIENT_NAME, MISSING_PROPERTY, PROTOCOL, CheckError, png_dimensions


SCRIPT = Path(__file__).with_name("check_breakout_mcp.py")


def png(width, height):
    def chunk(kind, data):
        return struct.pack(">I", len(data)) + kind + data + struct.pack(">I", zlib.crc32(kind + data))

    rows = bytes((width * 3 + 1) * height)
    return (b"\x89PNG\r\n\x1a\n" + chunk(b"IHDR", struct.pack(">IIBBBBB", width, height, 8, 2, 0, 0, 0))
            + chunk(b"IDAT", zlib.compress(rows)) + chunk(b"IEND", b""))


class Fixture(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def respond(self, code, body=b"", **headers):
        self.send_response(code)
        self.send_header("Content-Length", str(len(body)))
        for name, value in headers.items():
            self.send_header(name.replace("_", "-"), value)
        self.end_headers()
        self.wfile.write(body)

    def do_DELETE(self):
        self.server.closed += 1
        self.respond(204)

    def do_POST(self):
        request = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
        method = request["method"]
        params = request["params"]
        if self.headers.get("Authorization") or self.path != "/mcp":
            self.respond(403)
            return
        if method == "initialize":
            if params["clientInfo"]["name"] != CLIENT_NAME or params["protocolVersion"] != PROTOCOL:
                self.respond(400)
                return
            result = {"protocolVersion": PROTOCOL}
        elif self.headers.get("Mcp-Session-Id") != "offline-session":
            self.respond(400)
            return
        elif method == "notifications/initialized":
            self.respond(202)
            return
        else:
            tool, args = params["name"], params["arguments"]
            self.server.calls.append(tool)
            failed = False
            if not self.server.approved:
                failed, text = True, f"Client '{CLIENT_NAME}' awaits approval in Gaia's Mcp window."
            elif tool == "get_editor_state":
                project = "Another Project" if self.server.wrong_project else "Breakout ImSim"
                phase = "advancing" if self.server.advancing else "halted"
                text = (f"Project: /local/{project}.dll\nSelected screen: Gameplay\n"
                        f"Time: {phase} at update time {self.server.updates}\nBlocked: no")
            elif tool == "set_edit_mode":
                text = "Set the edit mode to " + args["name"] + "."
            elif tool == "step_frames":
                self.server.updates += args["frames"]
                self.server.advancing = self.server.leave_advancing
                text = f"Stepped {args['frames']} frames."
            elif tool == "get_property":
                if args["property_name"] == MISSING_PROPERTY:
                    failed, text = True, f"Ball has no property '{MISSING_PROPERTY}'."
                else:
                    value = 0 if self.server.stationary else self.server.updates
                    text = f"Vector3 = [{value} 0 0]"
            elif tool == "capture_viewport":
                dimensions = (8, 6) if args["include_editor"] else (4, 3)
                data = png(*dimensions)
                if self.server.bad_image and not args["include_editor"]:
                    data = data[:-1]
                text = {"type": "image", "mimeType": "image/png",
                        "data": base64.b64encode(data).decode()}
            else:
                self.respond(400)
                return
            content = text if isinstance(text, dict) else {"type": "text", "text": text}
            result = {"content": [content], "isError": failed}
        message = json.dumps({"jsonrpc": "2.0", "id": request.get("id"), "result": result}).encode()
        if method == "initialize":
            self.respond(200, message, Content_Type="application/json", Mcp_Session_Id="offline-session")
        else:
            self.respond(200, b": comment\n\nevent: message\ndata: " + message + b"\n\n",
                         Content_Type="text/event-stream")


class CheckTests(unittest.TestCase):
    def setUp(self):
        self.server = HTTPServer(("127.0.0.1", 0), Fixture)
        self.server.approved = True
        self.server.updates = self.server.closed = 0
        self.server.calls = []
        self.server.wrong_project = self.server.advancing = self.server.leave_advancing = False
        self.server.stationary = self.server.bad_image = False
        self.thread = threading.Thread(target=self.server.serve_forever, kwargs={"poll_interval": 0.01})
        self.thread.start()
        self.addCleanup(self.thread.join)
        self.addCleanup(self.server.server_close)
        self.addCleanup(self.server.shutdown)
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.output = Path(temporary.name) / "images"

    def run_cli(self, *args):
        return subprocess.run(
            [sys.executable, str(SCRIPT), "--port", str(self.server.server_port),
             "--output", str(self.output), *args],
            capture_output=True, text=True, timeout=5,
        )

    def test_move_pause_and_capture(self):
        result = self.run_cli()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(self.server.updates, 90)
        self.assertFalse(self.server.advancing)
        self.assertEqual(self.server.closed, 1)
        self.assertEqual(png_dimensions((self.output / "editor.png").read_bytes()), (8, 6))
        self.assertEqual(png_dimensions((self.output / "viewport.png").read_bytes()), (4, 3))

    def test_missing_property_is_nonzero(self):
        result = self.run_cli("--negative")
        self.assertEqual(result.returncode, 1)
        self.assertIn("no property", result.stderr)
        self.assertIn(MISSING_PROPERTY, result.stderr)

    def test_pending_approval_stops_before_edit(self):
        self.server.approved = False
        result = self.run_cli()
        self.assertEqual(result.returncode, 1)
        self.assertIn("awaits approval", result.stderr)
        self.assertEqual(self.server.calls, ["get_editor_state"])

    def test_wrong_project_stops_before_edit(self):
        self.server.wrong_project = True
        self.assertEqual(self.run_cli().returncode, 1)
        self.assertEqual(self.server.calls, ["get_editor_state"])

    def test_rejects_still_advancing(self):
        self.server.leave_advancing = True
        result = self.run_cli()
        self.assertEqual(result.returncode, 1)
        self.assertIn("paused", result.stderr)

    def test_rejects_stationary_ball(self):
        self.server.stationary = True
        result = self.run_cli()
        self.assertEqual(result.returncode, 1)
        self.assertIn("did not move", result.stderr)

    def test_rejects_corrupt_second_capture_before_writing(self):
        self.server.bad_image = True
        self.assertEqual(self.run_cli().returncode, 1)
        self.assertFalse(self.output.exists())

    def test_rejects_bad_png_crc(self):
        image = bytearray(png(3, 2))
        image[29] ^= 1
        with self.assertRaisesRegex(CheckError, "checksum"):
            png_dimensions(image)


if __name__ == "__main__":
    unittest.main()
