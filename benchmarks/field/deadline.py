"""Exercise the installed HTTP client against a real, slow loopback service."""
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
import subprocess
import threading
import time


class Slow(BaseHTTPRequestHandler):
    def log_message(self, *args):
        pass

    def do_POST(self):
        self.rfile.read(int(self.headers.get("Content-Length", "0")))
        self.server.calls += 1
        time.sleep(1.2)
        try:
            self.send_response(200)
            self.end_headers()
            self.wfile.write(b"{}")
        except OSError:
            pass  # the client timed out


if __name__ == "__main__":
    with ThreadingHTTPServer(("127.0.0.1", 0), Slow) as server:
        server.calls = 0
        threading.Thread(target=server.serve_forever, daemon=True).start()
        script = r"""
        library(aisdk)
        options(aisdk.retry_jitter = 0)
        started <- proc.time()[["elapsed"]]
        reply <- tryCatch(post_to_api(commandArgs(TRUE)[1L], list(), list(task = "deadline"),
          max_retries = 2L, initial_delay_ms = 50, total_timeout_seconds = 0.4),
          error = identity)
        cat(sprintf("elapsed=%.3f timeout=%s\n", proc.time()[["elapsed"]] - started,
                    inherits(reply, "aisdk_api_timeout_error")))
        stopifnot(inherits(reply, "aisdk_api_timeout_error"))
        """
        try:
            subprocess.run(["Rscript", "--vanilla", "-e", script,
                            f"http://127.0.0.1:{server.server_port}/"], check=True, timeout=20)
            print(f"server_requests={server.calls}")
            if server.calls != 1:
                raise SystemExit("The total budget expired but requests continued")
        finally:
            server.shutdown()
