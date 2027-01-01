"""Not for main. Gives an old Debian the packages of archive.debian.org, which the host fetches over https.

The old systems know neither today's TLS nor, on i386, how to resolve a name here. apt asks this by http_proxy.
"""
import http.server, shutil, sys, urllib.error, urllib.request


class Proxy(http.server.BaseHTTPRequestHandler):
    protocol_version = "HTTP/1.1"

    def do_GET(self):
        if not self.path.startswith("http://archive.debian.org/"):
            return self.send_error(403)
        try:
            with urllib.request.urlopen("https" + self.path[4:], timeout=120) as got:
                self.send_response(200)
                for h in ("Content-Length", "Content-Type", "Last-Modified"):
                    if got.headers[h]:
                        self.send_header(h, got.headers[h])
                self.end_headers()
                shutil.copyfileobj(got, self.wfile)
        except urllib.error.HTTPError as e:
            self.send_error(e.code)

    def log_message(self, *args):
        pass


http.server.ThreadingHTTPServer((sys.argv[1], int(sys.argv[2])), Proxy).serve_forever()
