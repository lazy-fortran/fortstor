#!/usr/bin/env python3
"""A small S3 server in memory for test/s3/s3.f90. It checks the signature of each request by itself, answers every fiftieth request
with 503 and closes every eleventh connection after the answer without saying so. Prints its port, and on SIGUSR1 the bytes of all
objects, on SIGUSR2 those of ranges that it has sent."""
import hashlib
import hmac
import os
import signal
import time
import urllib.parse
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from xml.sax.saxutils import escape

KEY, SECRET = "some-key", "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY"
objects, requests, sent = {}, [0], [0]
DELAY = float(os.environ.get("DELAY", 0))         # seconds before each answer, as for a distant server


def sign(key, text):
    return hmac.new(key, text.encode(), hashlib.sha256).digest()


class Handler(BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def log_message(self, *_):
        pass

    def is_signed(self, body):
        kind, _, rest = self.headers["Authorization"].partition(" ")
        fields = dict(part.strip().split("=", 1) for part in rest.split(","))
        key, day, region, service, end = fields["Credential"].split("/")
        path, _, query = self.path.partition("?")
        names = fields["SignedHeaders"].split(";")
        pairs = sorted(urllib.parse.parse_qsl(query, keep_blank_values=True))
        lines = [self.command, urllib.parse.quote(urllib.parse.unquote(path), safe="/-._~"),
                 "&".join(f"{urllib.parse.quote(a, safe='-._~')}={urllib.parse.quote(b, safe='-._~')}" for a, b in pairs),
                 *(f"{name}:{self.headers[name].strip()}" for name in names), "", ";".join(names), self.headers["x-amz-content-sha256"]]
        scope = f"{day}/{region}/{service}/{end}"
        text = "\n".join([kind, self.headers["x-amz-date"], scope, hashlib.sha256("\n".join(lines).encode()).hexdigest()])
        secret = ("AWS4" + SECRET).encode()
        for part in day, region, service, end:
            secret = sign(secret, part)
        return (key == KEY and hashlib.sha256(body).hexdigest() == self.headers["x-amz-content-sha256"]
                and hmac.compare_digest(sign(secret, text).hex(), fields["Signature"])
                and {"host", "x-amz-date", "x-amz-content-sha256"} <= set(names) and ("Range" not in self.headers or "range" in names))

    def answer(self, status, body=b""):
        self.send_response(status)
        if status != 204:
            self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body)

    def handle_any(self):
        body = self.rfile.read(int(self.headers.get("Content-Length", 0)))
        requests[0] += 1
        time.sleep(DELAY)
        self.close_connection = requests[0] % 11 == 0
        if requests[0] % 50 == 0:
            return self.answer(503)
        if not self.is_signed(body):
            return self.answer(403)
        path, _, query = self.path.partition("?")
        _, bucket, *rest = urllib.parse.unquote(path).split("/", 2)
        if bucket != "pages":
            return self.answer(404)
        if self.command == "GET" and not rest:
            return self.answer(200, self.make_list(dict(urllib.parse.parse_qsl(query))))
        name = rest[0]
        if self.command == "PUT":
            objects[name] = body
            return self.answer(200)
        if self.command == "DELETE":
            objects.pop(name, None)
            return self.answer(204)
        if name not in objects:
            return self.answer(404, b"<Error><Code>NoSuchKey</Code></Error>")
        if "Range" in self.headers:
            first, last = map(int, self.headers["Range"].removeprefix("bytes=").split("-"))
            sent[0] += last + 1 - first
            return self.answer(206, objects[name][first:last + 1])
        return self.answer(200, objects[name])

    do_GET = do_PUT = do_DELETE = handle_any

    def make_list(self, query):
        assert query["list-type"] == "2"
        names = sorted(n for n in objects if n.startswith(query.get("prefix", "")) and n > query.get("start-after", ""))
        lines = "".join(f"<Contents><Key>{escape(n)}</Key><Size>{len(objects[n])}</Size></Contents>" for n in names[:1000])
        return (f'<?xml version="1.0"?><ListBucketResult xmlns="http://s3.amazonaws.com/doc/2006-03-01/"><Name>pages</Name>'
                f"<IsTruncated>{str(len(names) > 1000).lower()}</IsTruncated>{lines}</ListBucketResult>").encode()


server = ThreadingHTTPServer(("127.0.0.1", 0), Handler)
print(server.server_address[1], flush=True)
signal.signal(signal.SIGUSR1, lambda *_: print(sum(map(len, list(objects.values()))), flush=True))
signal.signal(signal.SIGUSR2, lambda *_: print(sent[0], flush=True))
server.serve_forever()
