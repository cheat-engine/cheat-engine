#!/usr/bin/env python3
"""Tiny stdlib mock server for testaihttpclient integration tests.

Binds 0.0.0.0 so it is reachable from a Windows client over the WSL2 localhost
forward (127.0.0.1:PORT) — which is what the client's 127/8-only HTTP policy allows.

Routes (all POST):
  /ok        -> 200, echoes the exact request body bytes, then a snowman U+2603
                (tests UTF-8 request round-trip AND response round-trip)
  /echo401   -> 401, echoes the Authorization + X-API-Key request headers in the body
                (client must redact these secrets from ErrorText)
  /big401    -> 401, body repeats the Authorization secret thousands of times, so the
                pre-redaction excerpt is far larger than the 2048 B ErrorText cap
                (client must both redact the secret AND hard-cap ErrorText <= 2048 B)
  /redirect  -> 302 with a Location to another host (client must NOT follow)
  /big       -> 200, >8 MiB body (client must cap and fail)
  /slow      -> sleeps well past any test timeout, then 200 (client must time out)

Usage: python3 mockserver.py [port]   (default 8799)
"""
import sys, time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

PORT = int(sys.argv[1]) if len(sys.argv) > 1 else 8799
BIG = 9 * 1024 * 1024  # > 8 MiB cap


class H(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *a):  # quiet
        pass

    def _read_body(self):
        n = int(self.headers.get("Content-Length", 0) or 0)
        return self.rfile.read(n) if n else b""

    def do_POST(self):
        req = self._read_body()
        p = self.path.split("?", 1)[0]
        if p == "/ok":
            # Echo the raw request bytes back so the test can assert the client sent the
            # exact UTF-8 request body, then append a snowman for response round-trip.
            body = b'{"echo":"' + req + b'","msg":"hello \xe2\x98\x83 unicode"}'
            self.send_response(200)
            self.send_header("Content-Type", "application/json; charset=utf-8")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)
        elif p == "/big401":
            # A short secret repeated far past the 2048 B ErrorText cap. Redaction must
            # catch every occurrence AND the final ErrorText must still be <= 2048 B.
            auth = self.headers.get("Authorization", "")
            body = (auth + " ").encode("utf-8") * 5000
            self.send_response(401)
            self.send_header("Content-Type", "text/plain")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)
        elif p == "/echo401":
            auth = self.headers.get("Authorization", "")
            key = self.headers.get("X-API-Key", "")
            body = f'{{"error":"unauthorized","auth":"{auth}","key":"{key}"}}'.encode("utf-8")
            self.send_response(401)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(body)))
            self.end_headers()
            self.wfile.write(body)
        elif p == "/redirect":
            self.send_response(302)
            self.send_header("Location", "https://evil.example/stolen")
            self.send_header("Content-Length", "0")
            self.end_headers()
        elif p == "/big":
            self.send_response(200)
            self.send_header("Content-Type", "application/octet-stream")
            self.send_header("Content-Length", str(BIG))
            self.end_headers()
            chunk = b"x" * (64 * 1024)
            sent = 0
            try:
                while sent < BIG:
                    self.wfile.write(chunk[: min(len(chunk), BIG - sent)])
                    sent += len(chunk)
            except Exception:
                pass  # client aborts once it hits the cap — expected
        elif p == "/slow":
            time.sleep(60)
            self.send_response(200)
            self.send_header("Content-Length", "0")
            self.end_headers()
        else:
            self.send_response(404)
            self.send_header("Content-Length", "0")
            self.end_headers()


if __name__ == "__main__":
    srv = ThreadingHTTPServer(("0.0.0.0", PORT), H)
    print(f"mockserver listening on 0.0.0.0:{PORT}", flush=True)
    srv.serve_forever()
