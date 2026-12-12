"""A fake OpenID Connect provider on loopback, for scripts/e2e.sh: `fake-idp.py PORT SUB`."""
import base64
import hashlib
import json
import sys
import urllib.parse
from http.server import BaseHTTPRequestHandler, HTTPServer

PORT = int(sys.argv[1])
SUB = sys.argv[2]
ISS = f"http://127.0.0.1:{PORT}"
codes = {}


def b64(b):
    return base64.urlsafe_b64encode(b).rstrip(b"=").decode()


class H(BaseHTTPRequestHandler):
    def log_message(self, *a):
        pass

    def send(self, status, body=b"", headers=()):
        self.send_response(status)
        for k, v in headers:
            self.send_header(k, v)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def do_GET(self):
        u = urllib.parse.urlparse(self.path)
        q = dict(urllib.parse.parse_qsl(u.query))
        if u.path == "/.well-known/openid-configuration":
            doc = {"issuer": ISS, "authorization_endpoint": ISS + "/authorize",
                   "token_endpoint": ISS + "/token"}
            self.send(200, json.dumps(doc).encode(), [("Content-Type", "application/json")])
        elif u.path == "/authorize":
            assert q["code_challenge_method"] == "S256" and q["response_type"] == "code"
            code = b64(hashlib.sha256(q["state"].encode()).digest())
            codes[code] = q
            loc = q["redirect_uri"] + "?" + urllib.parse.urlencode(
                {"code": code, "state": q["state"], "iss": ISS})
            self.send(302, b"", [("Location", loc)])
        else:
            self.send(404)

    def do_POST(self):
        n = int(self.headers["Content-Length"])
        f = dict(urllib.parse.parse_qsl(self.rfile.read(n).decode()))
        q = codes.pop(f.get("code"), None)
        ok = (q is not None and f["grant_type"] == "authorization_code"
              and f["redirect_uri"] == q["redirect_uri"] and f["client_id"] == q["client_id"]
              and b64(hashlib.sha256(f["code_verifier"].encode()).digest())
              == q["code_challenge"])
        if not ok:
            self.send(400, b'{"error": "invalid_grant"}', [("Content-Type", "application/json")])
            return
        claims = {"iss": ISS, "aud": q["client_id"], "sub": SUB, "nonce": q["nonce"],
                  "exp": 4000000000, "iat": 1}
        tok = b64(b'{"alg":"ES256"}') + "." + b64(json.dumps(claims).encode()) + ".c2ln"
        self.send(200, json.dumps({"id_token": tok, "access_token": "a",
                                   "token_type": "Bearer"}).encode(),
                  [("Content-Type", "application/json")])


HTTPServer(("127.0.0.1", PORT), H).serve_forever()
