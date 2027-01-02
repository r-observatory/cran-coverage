"""Gives an old Debian the packages of archive.debian.org, which this fetches over https.

python3 -I scripts/debian_archive_proxy.py <address> <port>, for apt's http_proxy. Nothing else can be reached by it.
"""
import http.server
import shutil
import sys
import urllib.error
import urllib.request


class Proxy(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def do_GET(self):
        if not self.path.startswith("http://archive.debian.org/"):
            return self.send_error(403)
        try:
            with urllib.request.urlopen("https" + self.path[4:], timeout=120) as got:
                self.send_response(200)
                for name in ("Content-Length", "Content-Type", "Last-Modified"):
                    if got.headers[name]:
                        self.send_header(name, got.headers[name])
                self.end_headers()
                shutil.copyfileobj(got, self.wfile)
        except urllib.error.HTTPError as error:
            self.send_error(error.code)

    def log_message(self, *args):
        pass


http.server.ThreadingHTTPServer((sys.argv[1], int(sys.argv[2])), Proxy).serve_forever()
