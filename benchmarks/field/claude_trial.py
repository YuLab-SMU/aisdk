"""Run the installed Claude Code in print mode with a single isolated MCP tool."""

import json, http.client, http.server, os, secrets, signal, shutil, subprocess, sys, threading, time
from pathlib import Path
from tempfile import TemporaryDirectory


def write(file, data):
    tmp = file.with_suffix(".part")
    tmp.write_text(json.dumps(data, ensure_ascii=False))
    tmp.replace(file)


def mcp(cid, folder, deadline):
    """Use the same docker exec command, timeout, output cap and image limit as trial.R."""
    tool = dict(
        name="terminal",
        description="Run a Bash command in the project, or send exactly view_plot to inspect plot.png.",
        inputSchema=dict(
            type="object",
            properties={"command": {"type": "string"}},
            required=["command"],
            additionalProperties=False,
        ),
    )
    path = folder / "commands.json"
    actions = json.loads(path.read_text()) if path.exists() else []
    for line in sys.stdin:
        req = json.loads(line)
        if "id" not in req:
            continue
        method = req.get("method")
        res = {"jsonrpc": "2.0", "id": req["id"]}
        if method == "initialize":
            res["result"] = dict(
                protocolVersion=req["params"]["protocolVersion"],
                capabilities={"tools": {}},
                serverInfo={"name": "bench", "version": "1.0"},
            )
        elif method == "tools/list":
            res["result"] = {"tools": [tool]}
        elif method == "ping":
            res["result"] = {}
        elif method == "tools/call":
            try:
                if req["params"]["name"] != "terminal":
                    raise ValueError("Unexpected tool")
                cmd = req["params"]["arguments"]["command"]
                if (
                    len(actions) >= 28
                    or time.time() >= deadline
                    or not isinstance(cmd, str)
                    or not cmd.strip()
                ):
                    raise ValueError("Tool budget exhausted or invalid command")
                view = cmd == "view_plot"
                script = (
                    'test -f plot.png && test "$(stat -c%s plot.png)" -lt 1500000 && base64 -w0 plot.png'
                    if view
                    else 'timeout -k 1 25 bash -o pipefail -lc "$1" 2>&1 | { head -c 9000; cat >/dev/null; }; exit ${PIPESTATUS[0]}'
                )
                record = {"command": cmd, "status": None, "output": "Interrupted"}
                actions.append(record)
                write(path, actions)
                proc = subprocess.run(
                    ["docker", "exec", cid, "timeout", "28", "bash", "-c", script, "cmd", cmd],
                    capture_output=True,
                    timeout=32,
                )
                raw = proc.stdout.decode("utf8", errors="replace")
                text = raw[:8000]
                content = []
                if view:
                    if not proc.returncode and raw.startswith("iVBORw0KGgo"):
                        content.append(dict(type="image", mimeType="image/png", data=raw))
                        text = "Plot attached to next message."
                    else:
                        text = "No readable plot.png under 1.5 MB."
                record.update(status=proc.returncode, output=text)
                write(path, actions)
                if proc.returncode:
                    text = f"Shell exited {proc.returncode} " + text[:2000]
                res["result"] = dict(
                    content=[dict(type="text", text=text or "exit 0"), *content],
                    isError=bool(proc.returncode),
                )
            except Exception as exc:
                res["result"] = dict(
                    isError=True,
                    content=[dict(type="text", text=type(exc).__name__ + " or tool limit")],
                )
        else:
            res["error"] = dict(code=-32601, message="Unsupported method")
        print(json.dumps(res), flush=True)


def observe(item, counter, obj):
    """Collect terminal usage including cache reads and writes, once per stream."""
    if obj["type"] == "message_start":
        item["returned_model"] = obj["message"]["model"]
        if item["returned_model"] != item["requested"]:
            raise ValueError("wrong route")
        counter.update(obj["message"].get("usage") or {})
    if obj["type"] == "message_delta":
        counter.update(obj.get("usage") or {})
        stop = obj["delta"].get("stop_reason")
        if stop:
            item["reason"] = {
                "end_turn": "stop",
                "tool_use": "tool_calls",
                "max_tokens": "length",
            }.get(stop, stop)
            p = sum(
                counter.get(k, 0)
                for k in ("input_tokens", "cache_read_input_tokens", "cache_creation_input_tokens")
            )
            o = counter["output_tokens"]
            if p > 0 and o >= 0:
                item.update(prompt=p, output=o, tokens=p + o)


def run(cid, model, work, limits):
    from paired import collect

    if not __debug__ or limits != dict(calls=12, output=3200, seconds=300, tools=28):
        raise ValueError("Require assertions and the registered field limits")
    cli = shutil.which("claude")
    if not cli:
        raise FileNotFoundError("Claude Code required")
    home = Path(os.environ.get("BENCH_HOME", Path.home()))
    docker_config = os.environ.get("DOCKER_CONFIG", str(home / ".docker"))
    usage = []
    denied = []
    start = time.time()
    secret = secrets.token_hex(24)
    target = "workbuddy/" + model

    class Gate(http.server.BaseHTTPRequestHandler):
        timeout = 10

        def log_message(self, *args):
            pass

        def reject(self, reason):
            denied.append(reason)
            self.send_response(400)
            self.send_header("Content-Type", "application/json")
            self.end_headers()
            self.wfile.write(
                json.dumps(
                    dict(type="error", error=dict(type="invalid_request_error", message=reason))
                ).encode()
            )

        def do_POST(self):
            if self.headers.get("Authorization") != "Bearer " + secret:
                return self.reject("auth")
            if self.path.split("?")[0] != "/v1/messages":
                return self.reject("outside model endpoint")
            size = int(self.headers.get("Content-Length", 0))
            if not 0 < size <= 32 * 1024 * 1024:
                return self.reject("invalid payload size")
            payload = json.loads(self.rfile.read(size))
            if payload.get("model") != target:
                return self.reject("outside target model")
            if len(usage) >= limits["calls"] or time.time() - start >= limits["seconds"]:
                return self.reject("model budget exhausted")
            if not payload.get("stream"):
                return self.reject("require streaming")
            tools = [t["name"] for t in payload.get("tools", [])]
            if set(tools) - {"mcp__bench__terminal", "EndConversation", "ToolSearch"}:
                return self.reject("unexpected tool " + ",".join(tools))
            item = dict(
                role="worker", requested=target, reason="transport_error", tokens=None, tools=tools
            )
            usage.append(item)
            begun = time.time()
            write(work / "usage.json", usage)
            payload["max_tokens"] = limits["output"]
            payload["temperature"] = 0.7
            payload.pop("metadata", None)
            payload.pop("thinking", None)
            payload.pop("output_config", None)
            remaining = lambda: min(start + limits["seconds"], begun + 100) - time.time()
            upstream = http.client.HTTPConnection(
                "127.0.0.1", 3425, timeout=max(0.001, remaining())
            )
            try:
                upstream.request(
                    "POST",
                    "/v1/messages",
                    json.dumps(payload),
                    {"Content-Type": "application/json", "anthropic-version": "2023-06-01"},
                )
                r = upstream.getresponse()
                if r.status != 200:
                    raise RuntimeError("upstream_" + str(r.status))
                self.send_response(200)
                self.send_header("Content-Type", "text/event-stream")
                self.end_headers()
                counter = {}
                for line in r:
                    if remaining() <= 0:
                        raise TimeoutError()
                    if line.startswith(b"data:"):
                        obj = json.loads(line[5:])
                        observe(item, counter, obj)
                    self.wfile.write(line)
                if item.get("tokens") is None:
                    item["error_class"] = "missing_usage"
            except Exception as exc:
                item["error_class"] = (
                    str(exc) if isinstance(exc, RuntimeError) else type(exc).__name__.lower()
                )
                if not item.get("returned_model"):
                    self.reject(item["error_class"])
            finally:
                upstream.close()
                item["elapsed"] = round(time.time() - begun, 4)
                write(work / "usage.json", usage)

    broker = http.server.HTTPServer(("127.0.0.1", 0), Gate)
    threading.Thread(
        target=broker.serve_forever, kwargs={"poll_interval": 0.05}, daemon=True
    ).start()
    with TemporaryDirectory() as tmp:
        env = dict(
            HOME=tmp,
            PATH=os.environ["PATH"],
            LANG="en_US.UTF-8",
            DOCKER_CONFIG=docker_config,
            CLAUDE_CONFIG_DIR=tmp + "/.claude",
            CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC="1",
            ANTHROPIC_BASE_URL=f"http://127.0.0.1:{broker.server_port}",
            ANTHROPIC_AUTH_TOKEN=secret,
            CLAUDE_CODE_MAX_OUTPUT_TOKENS=str(limits["output"]),
            MAX_THINKING_TOKENS="0",
            ENABLE_TOOL_SEARCH="false",
            CLAUDE_CODE_DISABLE_AUTO_MEMORY="1",
            DISABLE_AUTOUPDATER="1",
        )
        if "DOCKER_HOST" in os.environ:
            env["DOCKER_HOST"] = os.environ["DOCKER_HOST"]
        config = {
            "mcpServers": {
                "bench": {
                    "command": sys.executable,
                    "args": [
                        "-B",
                        str(Path(__file__).resolve()),
                        cid,
                        str(work),
                        str(start + limits["seconds"]),
                    ],
                    "env": {"DOCKER_CONFIG": docker_config, "PATH": os.environ["PATH"]},
                }
            }
        }
        args = [
            cli,
            "-p",
            "--bare",
            "--model",
            target,
            "--output-format",
            "json",
            "--no-session-persistence",
            "--tools",
            "",
            "--mcp-config",
            json.dumps(config),
            "--strict-mcp-config",
            "--allowedTools",
            "mcp__bench__terminal",
            "--permission-mode",
            "dontAsk",
            "--append-system-prompt",
            (work / "rules.txt").read_text().strip(),
        ]
        try:
            proc = subprocess.Popen(
                args,
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                cwd=tmp,
                env=env,
                start_new_session=True,
            )
        except BaseException:
            broker.shutdown()
            broker.server_close()
            raise
        expired = False
        try:
            out, err = proc.communicate(
                (work / "question.txt").read_bytes(), timeout=limits["seconds"]
            )
        except subprocess.TimeoutExpired:
            expired = True
            os.killpg(proc.pid, signal.SIGKILL)
            out, err = proc.communicate(timeout=10)
        elapsed = round(time.time() - start, 4)
        broker.shutdown()
        broker.server_close()
        try:
            result = json.loads(out)
        except ValueError:
            result = {}
        sub = result.get("subtype", "process_error")
        normal = (
            not expired
            and not proc.returncode
            and sub == "success"
            and not result.get("is_error")
            and bool(result.get("result", "").strip())
            and bool(usage)
            and usage[-1]["reason"] == "stop"
        )
        reason = (
            "completed"
            if normal
            else "deadline" if expired else "budget" if len(usage) == limits["calls"] else sub
        )
        actions = work / "commands.json"
        if not actions.exists():
            write(actions, [])
        write(work / "usage.json", usage)
        write(
            work / "trace.json",
            dict(
                status="completed" if normal else "incomplete",
                text=result.get("result", "") if normal else "",
                decision={"reason": reason},
                seconds=elapsed,
                requests=usage,
                limits=dict(turns=12, max_tokens=3200, tool_calls=28, seconds=300),
                views=sum(x["command"] == "view_plot" for x in json.loads(actions.read_text())),
                claude=dict(
                    exit=proc.returncode,
                    subtype=sub,
                    num_turns=result.get("num_turns"),
                    blocked=denied,
                    usage=result.get("usage"),
                    denials=len(result.get("permission_denials", [])),
                ),
            ),
        )
        collect(cid, work)


if __name__ == "__main__":
    mcp(sys.argv[1], Path(sys.argv[2]), float(sys.argv[3]))
