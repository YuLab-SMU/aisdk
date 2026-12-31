"""Check partial output feedback with the same offline sandbox as a trial."""
import hashlib
from pathlib import Path
import subprocess
import sys
from tempfile import TemporaryDirectory

from paired import box, docker, put


def check(image):
    source = b"group,value\n1,2\n"
    with TemporaryDirectory() as tmp, box(image, "input.csv", source) as cid:
        digest = Path(tmp) / "input.sha256"
        digest.write_text(hashlib.sha256(source).hexdigest() + "\n")

        def expect(missing=""):
            code = """
                source("delivery.R")
                args <- commandArgs(TRUE)
                id <- args[1]
                path <- args[2]
                log <- new.env()
                log$actions <- list(list(status = 1))
                check <- delivery_snapshot()
                if (!nzchar(args[3])) stopifnot(is.null(check)) else {
                  stopifnot(identical(names(check), "feedback"),
                            grepl(args[3], check$feedback, fixed = TRUE))
                }
                stopifnot(is.null(log$table), is.null(log$signature), is.null(log$image))
            """
            subprocess.run(["Rscript", "--vanilla", "-e", code, cid, tmp, missing],
                           cwd=Path(__file__).parent, check=True)

        expect()
        put(cid, "analysis.R", b"# not executed\n")
        expect()
        put(cid, "result.csv", b"group,n,value\n1,1,2\n")
        expect("plot.png")
        put(cid, "plot.png", b"")
        expect("plot.png")
        docker("exec", cid, "rm", "result.csv")
        put(cid, "plot.png", b"unverified")
        expect("result.csv")
        docker("exec", cid, "ln", "-s", "input.csv", "result.csv")
        expect()
        docker("exec", cid, "rm", "result.csv")
        digest.write_text("0" * 64 + "\n")
        expect()


if __name__ == "__main__":
    check(sys.argv[1])
