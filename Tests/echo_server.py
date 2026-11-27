"""Local HTTP server for the transport tests in Tests/Main.lean.

It answers every POST like the Bot API would, with ``result`` describing what it received:
the method name, the content type and the decoded JSON body or multipart fields.
GET requests (file downloads) return ``file:<path>``. A few method names trigger errors.

Usage: python Tests/echo_server.py [port]      (default port 8765)
"""

import json
import sys
from email.parser import BytesParser
from email.policy import default
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

ERRORS = {
    "failRetry": (429, {"ok": False, "error_code": 429, "description": "Too Many Requests",
                        "parameters": {"retry_after": 3}}),
    "failForbidden": (403, {"ok": False, "error_code": 403,
                            "description": "Forbidden: bot was blocked by the user"}),
    "failGateway": (502, None),
}


class Handler(BaseHTTPRequestHandler):
    def log_message(self, *args):  # keep the test output clean
        pass

    def reply(self, status: int, body: bytes, ctype: str = "application/json") -> None:
        self.send_response(status)
        self.send_header("Content-Type", ctype)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_POST(self) -> None:
        body = self.rfile.read(int(self.headers.get("Content-Length", 0)))
        ctype = self.headers.get("Content-Type", "")
        method = self.path.rsplit("/", 1)[-1]
        if method in ERRORS:
            status, payload = ERRORS[method]
            self.reply(status, b"<html>Bad Gateway</html>" if payload is None
                       else json.dumps(payload).encode())
            return
        result = {"method": method, "content_type": ctype.split(";")[0],
                  "user_agent": self.headers.get("User-Agent", "")}
        if ctype.startswith("application/json"):
            result["json"] = json.loads(body.decode("utf-8"))
        elif ctype.startswith("multipart/form-data"):
            msg = BytesParser(policy=default).parsebytes(
                b"Content-Type: " + ctype.encode() + b"\r\n\r\n" + body)
            form = {}
            for part in msg.iter_parts():
                name = part.get_param("name", header="content-disposition")
                data = part.get_payload(decode=True)
                filename = part.get_filename()
                if filename is None:
                    form[name] = data.decode("utf-8")
                else:
                    form[name] = {"filename": filename, "content": data.decode("utf-8", "replace")}
            result["form"] = form
        self.reply(200, json.dumps({"ok": True, "result": result}, ensure_ascii=False).encode())

    def do_GET(self) -> None:
        self.reply(200, ("file:" + self.path).encode(), "application/octet-stream")


if __name__ == "__main__":
    port = int(sys.argv[1]) if len(sys.argv) > 1 else 8765
    print(f"echo server on http://127.0.0.1:{port}", flush=True)
    ThreadingHTTPServer(("127.0.0.1", port), Handler).serve_forever()
