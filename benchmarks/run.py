"""Run the offline P2 benchmarks from the package root with Python 3 and Rscript."""
import argparse
import json
import os
import subprocess
import tempfile
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer


class Fixture(BaseHTTPRequestHandler):
    lock = threading.Lock()
    trace = []
    active = 0
    peak = 0

    def log_message(self, *args):
        pass

    def do_GET(self):
        path = self.path.strip("/")
        cls = type(self)
        if path == "stats":
            with cls.lock:
                body = json.dumps(dict(trace=cls.trace, peak=cls.peak, active=cls.active))
                cls.trace = []
                cls.peak = 0
        else:
            with cls.lock:
                cls.active += 1
                cls.peak = max(cls.peak, cls.active)
                cls.trace.append(path)
            time.sleep(0.075)
            with cls.lock:
                cls.active -= 1
            body = path
        self.send_response(503 if path == "fail" else 200)
        self.send_header("Content-Length", str(len(body)))
        self.end_headers()
        self.wfile.write(body.encode())


class BenchmarkServer(ThreadingHTTPServer):
    request_queue_size = 64


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("iterations", type=int, nargs="?", default=11,
                        help="timed repetitions per case after warm-up (default 11)")
    parser.add_argument("output", nargs="?", help="CSV output directory (default a temporary directory)")
    args = parser.parse_args()
    if args.iterations < 1:
        parser.error("iterations must be positive")
    directory = args.output or tempfile.mkdtemp(prefix="aisdk-bench-")
    with BenchmarkServer(("127.0.0.1", 0), Fixture) as server:
        threading.Thread(target=server.serve_forever, daemon=True).start()
        env = dict(os.environ, NO_PROXY="127.0.0.1", no_proxy="127.0.0.1")
        try:
            subprocess.run(["Rscript", "--vanilla", "benchmarks/p2.R",
                            str(server.server_port), str(args.iterations), directory], check=True, env=env)
        finally:
            server.shutdown()
