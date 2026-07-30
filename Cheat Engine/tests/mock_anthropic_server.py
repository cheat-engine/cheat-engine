#!/usr/bin/env python3
"""Stdlib mock Anthropic Messages endpoint for the SendAnthropic integration test.

Binds 0.0.0.0 so a Windows client reaches it via the WSL2 localhost forward
(127.0.0.1:PORT) — the only HTTP host the client's loopback-only policy permits.

POST /v1/messages:
  - requires "x-api-key" to be exactly "integration-anthropic-key"
  - requires "anthropic-version" to be exactly "2023-06-01"
  - requires "Content-Type" whose media type is application/json (params ignored)
  - forbids any "Authorization" header (Anthropic auth rides only on x-api-key)
  - requires a JSON body with "model" == "claude-opus-4-8", a top-level "system"
    exactly "Provide advice only; do not claim you executed changes.",
    "max_tokens" == 2048, and a "messages" list containing a user
    message whose content is exactly "Hello there"
  -> 200 {"content":[{"type":"text","text":"integration-anthropic-ok"}]}
  anything malformed / missing -> 400

Usage: python3 mock_anthropic_server.py [port]   (default 8801)
"""
import sys, json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

PORT = int(sys.argv[1]) if len(sys.argv) > 1 else 8801


class H(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *a):  # quiet
        pass

    def _send(self, code, obj):
        body = json.dumps(obj).encode("utf-8")
        self.send_response(code)
        self.send_header("Content-Type", "application/json")
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_POST(self):
        if self.path.split("?", 1)[0] != "/v1/messages":
            return self._send(404, {"error": "not found"})

        if self.headers.get("x-api-key", "") != "integration-anthropic-key":
            return self._send(400, {"error": "bad or missing x-api-key"})
        if self.headers.get("anthropic-version", "") != "2023-06-01":
            return self._send(400, {"error": "bad or missing anthropic-version"})
        # Anthropic auth is x-api-key only; an Authorization header must never appear.
        if self.headers.get("Authorization") is not None:
            return self._send(400, {"error": "unexpected Authorization header"})
        # Content-Type media type must be application/json (charset/params allowed).
        if self.headers.get("Content-Type", "").split(";", 1)[0].strip().lower() != "application/json":
            return self._send(400, {"error": "Content-Type must be application/json"})

        n = int(self.headers.get("Content-Length", 0) or 0)
        try:
            req = json.loads(self.rfile.read(n) if n else b"")
        except Exception:
            return self._send(400, {"error": "body is not valid JSON"})

        if req.get("model") != "claude-opus-4-8":
            return self._send(400, {"error": "model must be claude-opus-4-8"})
        # system is a fixed TOP-LEVEL string field (never a message).
        if req.get("system") != "Provide advice only; do not claim you executed changes.":
            return self._send(400, {"error": "unexpected top-level system string"})
        if req.get("max_tokens") != 2048:
            return self._send(400, {"error": "max_tokens must be 2048"})
        msgs = req.get("messages")
        if not isinstance(msgs, list) or not any(
            isinstance(m, dict) and m.get("role") == "user"
            and m.get("content") == "Hello there" for m in msgs
        ):
            return self._send(400, {"error": "expected a user message with content 'Hello there'"})

        self._send(200, {"content": [
            {"type": "text", "text": "integration-anthropic-ok"}
        ]})


if __name__ == "__main__":
    srv = ThreadingHTTPServer(("0.0.0.0", PORT), H)
    print(f"mock_anthropic_server listening on 0.0.0.0:{PORT}", flush=True)
    srv.serve_forever()
