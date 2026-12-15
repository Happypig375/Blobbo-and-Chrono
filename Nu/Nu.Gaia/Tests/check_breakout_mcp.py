"""Run a model-free Breakout ImSim check against Gaia's local MCP endpoint."""

import argparse
import base64
import http.client
import json
import math
import re
import struct
import sys
import zlib
from contextlib import suppress
from pathlib import Path


CLIENT_NAME = "Gaia Breakout Check"
PROTOCOL = "2025-11-25"
BALL = "Gameplay/Scene/Ball"
MISSING_PROPERTY = "GaiaBreakoutCheckMissingProperty"
MAX_RESPONSE = 32 * 1024 * 1024


class CheckError(Exception):
    pass


def read_reply(response, request_id):
    content_type = response.getheader("Content-Type", "").split(";")[0]
    if content_type == "application/json":
        body = response.read(MAX_RESPONSE + 1)
        if len(body) > MAX_RESPONSE:
            raise CheckError("MCP reply exceeds the size limit")
        message = json.loads(body)
        if message.get("id") == request_id:
            return message
    elif content_type == "text/event-stream":
        parts = []
        remaining = MAX_RESPONSE
        while remaining:
            line = response.readline(remaining)
            if not line:
                break
            remaining -= len(line)
            if line.startswith(b"data:"):
                parts.append(line[5:].lstrip(b" ").rstrip(b"\r\n"))
            elif not line.strip() and parts:
                message = json.loads(b"\n".join(parts))
                if message.get("id") == request_id:
                    return message
                parts.clear()
    raise CheckError("No matching JSON-RPC reply from Gaia")


class GaiaMcp:
    def __init__(self, port):
        self.port = port
        self.session = None
        self.request_id = 0
        self.host = None

    def connect(self, timeout):
        # Gaia's localhost listener may bind either IP version. Try both only
        # before sending a request, so a mutating tool call is never retried.
        for host in (self.host,) if self.host else ("127.0.0.1", "::1"):
            connection = http.client.HTTPConnection(host, self.port, timeout=timeout)
            try:
                connection.connect()
            except OSError:
                connection.close()
                if self.host or host == "::1":
                    raise
            else:
                self.host = host
                return connection

    def request(self, method, params, notification=False):
        self.request_id += 1
        request = {"jsonrpc": "2.0", "method": method, "params": params}
        if not notification:
            request["id"] = self.request_id
        headers = {
            "Host": f"localhost:{self.port}",
            "Content-Type": "application/json",
            "Accept": "application/json, text/event-stream",
        }
        if self.session:
            headers["Mcp-Session-Id"] = self.session
            headers["MCP-Protocol-Version"] = PROTOCOL
        # Connect directly to loopback without proxy or redirect handling.
        connection = self.connect(15)
        try:
            connection.request("POST", "/mcp", json.dumps(request), headers)
            response = connection.getresponse()
            if response.status == 202 and notification:
                return None
            if response.status >= 400:
                raise CheckError(f"{method}: HTTP {response.status} from Gaia")
            if notification:
                return None
            message = read_reply(response, self.request_id)
            if "error" in message:
                raise CheckError(f"{method}: {message['error']['message']}")
            if method == "initialize":
                self.session = response.getheader("Mcp-Session-Id")
            return message["result"]
        finally:
            connection.close()

    def initialize(self):
        result = self.request("initialize", {
            "protocolVersion": PROTOCOL,
            "capabilities": {},
            "clientInfo": {"name": CLIENT_NAME, "version": "1.0"},
        })
        if result.get("protocolVersion") != PROTOCOL or not self.session:
            raise CheckError(f"Gaia did not establish an MCP {PROTOCOL} session")
        self.request("notifications/initialized", {}, notification=True)

    def call(self, tool_name, **arguments):
        result = self.request("tools/call", {"name": tool_name, "arguments": arguments})
        content = result["content"]
        if result.get("isError"):
            detail = "\n".join(block["text"] for block in content if block["type"] == "text")
            raise CheckError(f"{tool_name}: {detail or 'Gaia reported a tool error'}")
        return content

    def text(self, tool_name, **arguments):
        return "\n".join(block["text"] for block in self.call(tool_name, **arguments)
                         if block["type"] == "text")

    def close(self):
        if self.session:
            with suppress(OSError, http.client.HTTPException):
                connection = self.connect(3)
                try:
                    connection.request("DELETE", "/mcp", headers={
                        "Host": f"localhost:{self.port}",
                        "Mcp-Session-Id": self.session,
                        "MCP-Protocol-Version": PROTOCOL,
                    })
                    connection.getresponse().close()
                finally:
                    connection.close()


def paused_state(client):
    state = client.text("get_editor_state")
    project = re.search(r"^Project: (.+)$", state, re.MULTILINE)
    if not project or project[1].replace("\\", "/").rsplit("/", 1)[-1] != "Breakout ImSim.dll":
        raise CheckError("Open the Breakout ImSim project before running this check")
    if "Blocked: no" not in state.splitlines():
        raise CheckError("Clear the editor dialog before running this check")
    time = re.search(r"^Time: halted at update time (\d+)$", state, re.MULTILINE)
    if not time:
        raise CheckError("Expected Gaia to be paused")
    return state, int(time[1])


def step(client, frames):
    _, before = paused_state(client)
    reply = client.text("step_frames", frames=frames)
    state, after = paused_state(client)
    if reply.splitlines()[:1] != [f"Stepped {frames} frames."] or after - before != frames:
        raise CheckError(f"Expected {frames} updates, got {after - before}")
    return state


def ball_vector(client, name):
    reply = client.text("get_property", address=BALL, property_name=name)
    match = re.fullmatch(r"[^\n=]+ = \[([^\[\]]+)\]\s*", reply)
    if not match:
        raise CheckError(f"Expected a numeric vector for the ball's {name}")
    values = tuple(float(value) for value in match[1].split())
    if len(values) != 3 or not all(map(math.isfinite, values)):
        raise CheckError(f"Expected a finite three-component vector for the ball's {name}")
    return values


def png_dimensions(png):
    """Check Gaia's non-interlaced PNG container and decompress its scanlines."""
    if not png.startswith(b"\x89PNG\r\n\x1a\n"):
        raise CheckError("Invalid PNG signature")
    offset = 8
    header = None
    image_data = []
    palette_size = 0
    while offset + 12 <= len(png):
        size, kind = struct.unpack_from(">I4s", png, offset)
        end = offset + 8 + size
        if end + 4 > len(png):
            raise CheckError("Truncated PNG chunk")
        data = png[offset + 8:end]
        if zlib.crc32(kind + data) != struct.unpack_from(">I", png, end)[0]:
            raise CheckError("Invalid PNG chunk checksum")
        if kind == b"IHDR" and offset == 8 and size == 13:
            header = struct.unpack(">IIBBBBB", data)
        elif header is None or kind == b"IHDR":
            raise CheckError("Invalid PNG header")
        elif kind == b"PLTE":
            palette_size = size
        elif kind == b"IDAT":
            image_data.append(data)
        elif kind == b"IEND" and size == 0 and end + 4 == len(png):
            break
        offset = end + 4
    else:
        raise CheckError("Missing complete PNG end chunk")
    width, height, depth, color, compression, filtering, interlace = header
    channels = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}.get(color, 0)
    depths = (1, 2, 4, 8) if color == 3 else (1, 2, 4, 8, 16) if color == 0 else (8, 16)
    if not (width and height and channels and depth in depths and image_data) or any(
        (compression, filtering, interlace)
    ) or (color == 3 and not (3 <= palette_size <= 3 * (2 ** depth) and palette_size % 3 == 0)):
        raise CheckError("Unsupported or incomplete PNG")
    row_size = (width * channels * depth + 7) // 8 + 1
    expected = row_size * height
    if expected > 64 * 1024 * 1024:
        raise CheckError("PNG dimensions exceed the decode limit")
    decoder = zlib.decompressobj()
    pixels = decoder.decompress(b"".join(image_data), expected + 1)
    if (len(pixels) != expected or not decoder.eof or decoder.unused_data
            or any(value > 4 for value in pixels[::row_size])):
        raise CheckError("Invalid PNG scanlines")
    return width, height


def capture(client, include_editor):
    images = [block["data"] for block in client.call("capture_viewport", include_editor=include_editor)
              if block["type"] == "image" and block.get("mimeType") == "image/png"]
    if len(images) != 1:
        raise CheckError("Expected exactly one PNG from capture_viewport")
    png = base64.b64decode(images[0], validate=True)
    return png, png_dimensions(png)


def run_check(client, output):
    paused_state(client)
    client.text("set_edit_mode", name="Gameplay")
    state = step(client, 60)
    if "Selected screen: Gameplay" not in state.splitlines():
        raise CheckError("Expected Breakout Gameplay after 60 updates")
    ball_vector(client, "LinearVelocity")
    start = ball_vector(client, "Position")
    step(client, 30)
    end = ball_vector(client, "Position")
    if end == start:
        raise CheckError("The Breakout ball did not move during 30 updates")
    print(f"Ball moved from {start} to {end}; Gaia is paused.")
    editor, editor_size = capture(client, True)
    viewport, viewport_size = capture(client, False)
    paused_state(client)
    output.mkdir(parents=True, exist_ok=True)
    for name, png, size in (("editor.png", editor, editor_size), ("viewport.png", viewport, viewport_size)):
        path = output / name
        path.write_bytes(png)
        print(f"{path} ({size[0]}x{size[1]})")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--port", type=int, default=8800, metavar="PORT")
    parser.add_argument("--output", type=Path, default=Path("breakout-mcp-results"), metavar="DIR")
    parser.add_argument("--negative", action="store_true",
                        help="request a missing Ball property in the running fixture and exit nonzero")
    args = parser.parse_args()
    if not 1 <= args.port <= 65535:
        parser.error("--port must be between 1 and 65535")
    client = GaiaMcp(args.port)
    try:
        client.initialize()
        if args.negative:
            paused_state(client)
            ball_vector(client, "Position")
            client.text("get_property", address=BALL, property_name=MISSING_PROPERTY)
            raise CheckError("Gaia unexpectedly accepted the missing property")
        run_check(client, args.output)
        return 0
    except (CheckError, OSError, ValueError, KeyError, TypeError, http.client.HTTPException, zlib.error) as exc:
        print(f"Breakout MCP check failed: {exc}", file=sys.stderr)
        return 1
    finally:
        client.close()


if __name__ == "__main__":
    sys.exit(main())
