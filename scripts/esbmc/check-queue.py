#!/usr/bin/env python3
"""Check the shared-memory queue's wait and wake protocol with ESBMC.

usage: check-queue.py [--long] [path to esbmc]

See README.md in this directory for what a pass means.
"""
import os
import re
import shutil
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor

HERE = os.path.dirname(os.path.abspath(__file__))
STORAGE = os.path.join(HERE, "..", "..", "include", "hobbes", "storage.H")
TIMEOUT = 900
JOBS = min(4, os.cpu_count() or 1)

# mistakes that the check must find: (the text to change, what to)
RECHECK = ("            if (writePosition() == ri) {", "            if (true) {")
WAKE = ("PRIV_HSTORE_STATE_UNBLOCKED) == PRIV_HSTORE_STATE_READER_WAITING)", "PRIV_HSTORE_STATE_UNBLOCKED) == 77)")
WAKE_WRITER = ("PRIV_HSTORE_STATE_UNBLOCKED) == PRIV_HSTORE_STATE_WRITER_WAITING)", "PRIV_HSTORE_STATE_UNBLOCKED) == 77)")
FULL = ("while (PRIV_HSTORE_UNLIKELY(checkedReadIndex() == nwi))", "while (false)")

# values to send, size of the queue (one place is never used), context switches
QUICK = [(1, 2, 3), (2, 3, 2), (3, 4, 2)]
LONG = [(2, 2, 3)]  # the writer finds the queue full, and waits
MISTAKES = [
    ("reader sleeps without looking again", (1, 2, 3), RECHECK),
    ("writer does not wake the reader", (1, 2, 3), WAKE),
    ("reader does not wake the writer", (2, 2, 3), WAKE_WRITER),
    ("writer ignores a full queue", (2, 2, 2), FULL),
]


def checks(bounds):
    """name, bounds, mistake to make, is it only whether both sides finish?"""
    for b in bounds:
        name = f"{b[0]} value(s), queue of {b[1]}, {b[2]} switches"
        yield name, b, None, False
        yield f"{name}: can finish", b, None, True
    for name, b, mistake in MISTAKES:
        yield f"broken: {name}", b, mistake, False


def replace_once(text, old, new):
    if text.count(old) != 1:
        sys.exit(f"storage.H has changed: {text.count(old)} of {old.strip()!r}, where this expects one")
    return text.replace(old, new)


def block(lines, start, end):
    """the lines from the one that starts with 'start' to the next that is 'end'"""
    at = [i for i, l in enumerate(lines) if l.startswith(start)]
    if len(at) != 1:
        sys.exit(f"storage.H has changed: {len(at)} lines start with {start!r}, where this expects one")
    i = at[0]
    j = next(k for k in range(i, len(lines)) if lines[k] == end)
    return i, j


def queue_class(lines, name, members):
    """a class as it is, but made over a queue that is already there"""
    i, j = block(lines, f"class {name} {{", "};")
    body = lines[i : j + 1]
    for start in (f"  {name}(", f"  ~{name}()"):
        a, b = block(body, start, "  }")
        del body[a : b + 1]
    at = body.index("public:") + 1
    body.insert(at, f"  explicit {name}(const pqueue_config& c) : cfg(c), waitFn(modelWait), wakeFn(modelWake){members} {{}}")
    return body


def extract():
    with open(STORAGE, encoding="utf-8") as f:
        lines = f.read().split("\n")
    macros = [l for l in lines if re.match(r"#define PRIV_HSTORE_(PAGE_)?STATE_", l)]
    i, j = block(lines, "struct pqueue_config {", "};")
    return "\n".join(
        macros
        + ['#include "queue_model.h"']
        # no backing off: it only repeats the look that comes before it
        + ["#define PRIV_HSTORE_SPIN_MAX 1", "#define PRIV_HSTORE_SPIN_MIN 1"]
        + lines[i : j + 1]
        + queue_class(lines, "writer", "")
        + queue_class(lines, "reader", ", midtxnp(nullptr), midtxn(false)")
        + [""]
    )


def run(esbmc, source, tmp, index, check):
    name, (values, count, switches), broken, finishes = check
    work = os.path.join(tmp, str(index))
    os.mkdir(work)
    for f in ("queue_model.h", "queue_protocol.cpp"):
        shutil.copy(os.path.join(HERE, f), work)
    with open(os.path.join(work, "queue_extracted.h"), "w", encoding="utf-8") as f:
        f.write(replace_once(source, *broken) if broken else source)
    cmd = [
        esbmc, "queue_protocol.cpp", "--std", "c++17", "-D", f"VALUES={values}", "-D", f"COUNT={count}",
        "--context-bound", str(switches), "--unwind", str(max(3, values + 1)), "--no-unwinding-assertions",
        # its partial-order reduction missed a lost wake-up that is there (9.0.2)
        "--no-por",
        # where the code points is the fuzz harness's to check
        "--no-pointer-check", "--no-bounds-check", "--no-align-check", "--no-div-by-zero-check",
    ]  # fmt: skip
    if finishes:
        cmd += ["-D", "FINISHES"]
    try:
        p = subprocess.run(cmd, cwd=work, timeout=TIMEOUT, capture_output=True, text=True, check=False)
        out = p.stdout + p.stderr
    except subprocess.TimeoutExpired:
        return name, False, f"no answer in {TIMEOUT}s"
    must_fail = finishes or broken is not None
    if "VERIFICATION SUCCESSFUL" in out:
        return name, not must_fail, "NO, so its pass means little" if finishes else "NOT CAUGHT" if broken else "passes"
    if "VERIFICATION FAILED" in out:
        m = re.search(r"Violated property:\n(?:  file .*\n|.*function .*\n)*  (.+)", out)
        why = m.group(1).strip() if m else "see ESBMC"
        if finishes:
            return name, why == "both sides finish", "yes" if why == "both sides finish" else f"FAILS: {why}"
        return name, must_fail, f"caught: {why}" if broken else f"FAILS: {why}"
    return name, False, "ESBMC did not run:\n" + out[-2000:]


def main():
    args = sys.argv[1:]
    long = "--long" in args
    if long:
        args.remove("--long")
    esbmc = shutil.which(args[0] if args else "esbmc")
    if esbmc is None:
        sys.exit("esbmc not found: https://github.com/esbmc/esbmc/releases")
    esbmc = os.path.abspath(esbmc)
    source = extract()
    with tempfile.TemporaryDirectory() as tmp, ThreadPoolExecutor(JOBS) as pool:
        results = list(pool.map(lambda c: run(esbmc, source, tmp, c[0], c[1]), enumerate(checks(QUICK + LONG if long else QUICK))))
    for name, _, what in results:
        print(f"{name:48} {what}")
    sys.exit(0 if all(ok for _, ok, _ in results) else 1)


if __name__ == "__main__":
    main()
