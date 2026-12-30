"""Regression only. Kill a local probe between two calls, without an inference or container."""
import json
from pathlib import Path
import subprocess
import tempfile
import time

from delivery_score import trial_usage


def check():
    here = Path(__file__).resolve().parent
    driver = (here / "trial.R").read_text()
    prefix, boundary, _ = driver.partition("command <- function(command)")
    assert boundary
    with tempfile.TemporaryDirectory() as tmp:
        folder = Path(tmp)
        (folder / "question.txt").write_text("probe\n")
        (folder / "rules.txt").write_text("probe\n")
        script = folder / "probe.R"
        script.write_text(prefix + '''
backend <- list(do_generate = function(params) {
  if (length(log$requests) == 2L) {
    file.create(file.path(path, "waiting"))
    Sys.sleep(120)
  }
  list(usage = list(total_tokens = 31, prompt_tokens = 11, completion_tokens = 20),
       raw_response = list(model = "probe"), text = "private result", finish_reason = "stop")
})
params <- list(messages = list(list(role = "user", content = "private question")))
invisible(meter$do_generate(params))
invisible(meter$do_generate(params))
''')
        args = ["Rscript", "--vanilla", str(script), "0"*64, "cli", "probe", tmp, "2", "100"]
        with subprocess.Popen(args) as child:
            try:
                end = time.monotonic() + 30
                while not (folder / "waiting").exists():
                    if child.poll() is not None or time.monotonic() >= end:
                        raise RuntimeError("The driver did not reach the second request")
                    time.sleep(.05)
            finally:
                child.kill()
                child.wait()
        ledger = (folder / "usage.json").read_text()
        assert "private" not in ledger
        assert json.loads(ledger)[0]["output"] == 20
        assert not (folder / "trace.json").exists()
        assert trial_usage(folder, {}) == dict(calls=2, missing_usage=1, usage_complete=False,
                                              interrupted=1, tokens=31)
        print("Retained the first charge, marked the second request unknown, no text persisted.")


if __name__ == "__main__":
    check()
