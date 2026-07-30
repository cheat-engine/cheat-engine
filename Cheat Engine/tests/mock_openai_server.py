#!/usr/bin/env python3
"""Stdlib mock OpenAI Chat Completions endpoint for the SendOpenAI integration test.

Binds 0.0.0.0 so a Windows client reaches it via the WSL2 localhost forward
(127.0.0.1:PORT) — the only HTTP host the client's loopback-only policy permits.

POST /chat/completions:
  - requires "Authorization" to be exactly "Bearer sk-dummy-integration-key"
    (the key the integration provider sends)
  - requires "Content-Type" whose media type is application/json (params ignored)
  - requires a JSON body with "model" == "gpt-4o" and a "messages" list that
    contains a user message whose content is exactly "Hello there"
  -> 200 {"choices":[{"message":{"role":"assistant","content":"integration-ok"}}]}
  anything malformed / missing -> 400

Usage: python3 mock_openai_server.py [port]   (default 8800)
"""
import sys, json
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

PORT = int(sys.argv[1]) if len(sys.argv) > 1 else 8800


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
        if self.path.split("?", 1)[0] != "/chat/completions":
            return self._send(404, {"error": "not found"})

        if self.headers.get("Authorization", "") != "Bearer sk-dummy-integration-key":
            return self._send(400, {"error": "bad or missing bearer token"})
        # Content-Type media type must be application/json (charset/params allowed).
        if self.headers.get("Content-Type", "").split(";", 1)[0].strip().lower() != "application/json":
            return self._send(400, {"error": "Content-Type must be application/json"})

        n = int(self.headers.get("Content-Length", 0) or 0)
        try:
            req = json.loads(self.rfile.read(n) if n else b"")
        except Exception:
            return self._send(400, {"error": "body is not valid JSON"})

        if req.get("model") != "gpt-4o":
            return self._send(400, {"error": "model must be gpt-4o"})
        msgs = req.get("messages")
        if not isinstance(msgs, list) or not any(
            isinstance(m, dict) and m.get("role") == "user"
            and m.get("content") == "Hello there" for m in msgs
        ):
            return self._send(400, {"error": "expected a user message with content 'Hello there'"})

        self._send(200, {"choices": [
            {"message": {"role": "assistant", "content": "integration-ok"}}
        ]})


if __name__ == "__main__":
    srv = ThreadingHTTPServer(("0.0.0.0", PORT), H)
    print(f"mock_openai_server listening on 0.0.0.0:{PORT}", flush=True)
    srv.serve_forever()
