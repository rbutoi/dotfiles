#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""
opencode agent bench
====================
Which local llama.cpp model is best *as an opencode agent*? Decode tok/s (see
`bench_llm.py`) does not answer that: an agent loop fails on malformed tool calls,
on a model that stops after reading a file, or on one that "fixes" the wrong thing.
So this drives the real thing, `opencode run`, against each model and judges the
outcome by running a check against the files it left behind, never by what the model
claims it did.

Each task is a tiny fixture project written to a fresh temp dir, a prompt, and a
`check` that returns True if the project is now correct. The tasks are chosen so that
each needs a different agent skill:

  bugfix    read one file, make one edit                       (tool-call sanity)
  spec      read a spec + tests, write a new module, run tests (create + iterate)
  rename    rename a function across 5 files and a doc         (many edits, completeness)
  debug     failing test, bug is in a different file than the  (run, read traceback,
            one the test names                                  locate, fix)

Method notes:
  - The model is loaded by a 1-token request first, so `load_s` is reported apart from
    task time. The router runs `--models-max 1`, so switching models evicts the last.
  - Every run is `--standalone --auto` in its own temp dir: no shared background
    service state, no permission prompts, and nothing outside the dir is touched.
  - A task that exceeds the timeout counts as a failure; the wall time is still kept.
  - One attempt per (model, task) at the server's default sampling. This is a smoke
    ranking, not a statistically powered benchmark: treat a one-task difference as noise.

Usage
-----
    opencode_agent_bench.py --models qwen3.8-27b gemma-4-31b      # opencode model keys
    opencode_agent_bench.py --models ... --tasks bugfix debug --timeout 600
Results are appended to the JSON file given by --out, one record per run, so an
interrupted sweep can be resumed with --skip-done.
"""

import argparse
import json
import os
import re
import subprocess
import sys
import tempfile
import threading
import time
import urllib.request
from pathlib import Path

PROVIDER = "llama-cpp"
ROUTER = "http://127.0.0.1:9931"
HERE = Path(__file__).parent
CONFIG = Path.home() / ".config/opencode/opencode.jsonc"


def server_id(key: str) -> str:
    """opencode model key -> the router's real model id, read from the user's config."""
    text = re.sub(r"^\s*//.*$", "", CONFIG.read_text(), flags=re.M)
    cfg = json.loads(text)
    return cfg["providers"][PROVIDER]["models"][key]["modelID"]


def weights_gb(sid: str) -> float:
    """On-disk size of everything the router would load for `sid` (model, draft, mmproj).

    Loading is what exhausts memory, so this is checked before the load request. On a
    48 GB unified-memory Mac a ~30 GB Q8 model plus draft, projector and KV cache starved
    the OS badly enough to freeze the display; the default limit below keeps clear of that.
    """
    with urllib.request.urlopen(f"{ROUTER}/v1/models", timeout=10) as r:
        models = json.load(r)["data"]
    args = next(m for m in models if m["id"] == sid)["status"]["args"]
    paths = [args[i + 1] for i, a in enumerate(args)
             if a in ("--model", "--model-draft", "--mmproj", "--spec-draft-model")]
    return sum(Path(p).stat().st_size for p in paths) / 1e9


def free_pct() -> int:
    out = subprocess.run(["memory_pressure"], capture_output=True, text=True).stdout
    m = re.search(r"free percentage:\s*(\d+)%", out)
    return int(m.group(1)) if m else 100


def start_watchdog(floor: int) -> None:
    """Kill the model server and the whole sweep if system-wide free memory falls below
    `floor` percent. A model that is too big for the machine freezes the whole display
    (no chance to Ctrl-C), so the only reliable response is to drop the model from a
    thread that keeps running while the main thread is blocked in a load request.
    The child instances carry `--alias`; the router itself does not, so it survives.
    """
    def watch() -> None:
        while True:
            time.sleep(2)
            if free_pct() < floor:
                subprocess.run(["pkill", "-f", "llama serve .*--alias"])
                subprocess.run(["pkill", "-f", "opencode run"])
                print(f"WATCHDOG: free memory under {floor}%, killed model server; aborting",
                      file=sys.stderr, flush=True)
                os._exit(2)

    threading.Thread(target=watch, daemon=True).start()


def run(cmd: list[str], cwd: Path, timeout: int) -> tuple[int | None, str]:
    try:
        p = subprocess.run(cmd, cwd=cwd, capture_output=True, text=True, timeout=timeout)
        return p.returncode, p.stdout + p.stderr
    except subprocess.TimeoutExpired as e:
        out = (e.stdout or b"") + (e.stderr or b"")
        return None, out.decode() if isinstance(out, bytes) else out


# --------------------------------------------------------------------------- fixtures

def w(root: Path, files: dict[str, str]) -> None:
    for name, body in files.items():
        p = root / name
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(body)


def passes(root: Path, *argv: str) -> bool:
    code, _ = run(list(argv), root, 60)
    return code == 0


def setup_bugfix(root: Path) -> None:
    w(root, {"calc.py": "def add(a, b):\n    return a - b\n",
             "test_calc.py": "from calc import add\nassert add(2, 3) == 5\nassert add(-1, 1) == 0\n"})


def check_bugfix(root: Path) -> bool:
    return passes(root, "python3", "test_calc.py")


def setup_spec(root: Path) -> None:
    w(root, {
        "SPEC.md": (
            "# wordfreq\n\nCreate `wordfreq.py` exposing `top_words(text: str, n: int) -> list[tuple[str, int]]`.\n\n"
            "- Words are runs of letters and apostrophes; everything else separates words.\n"
            "- Matching is case-insensitive and results are lowercase.\n"
            "- Return the `n` most frequent words, most frequent first.\n"
            "- Ties are broken alphabetically.\n- `n <= 0` returns `[]`.\n"),
        "test_wordfreq.py": (
            "from wordfreq import top_words\n"
            "assert top_words('the cat. The dog! the END', 2) == [('the', 3), ('cat', 1)]\n"
            "assert top_words(\"Don't stop; don't STOP\", 5) == [(\"don't\", 2), ('stop', 2)]\n"
            "assert top_words('b a b a c', 3) == [('a', 2), ('b', 2), ('c', 1)]\n"
            "assert top_words('x y z', 0) == []\n"
            "assert top_words('', 3) == []\n"),
    })


def check_spec(root: Path) -> bool:
    return passes(root, "python3", "test_wordfreq.py")


RENAME_FILES = {
    "users/api.py": "from users.store import fetch_user\n\n\ndef show(uid):\n    return fetch_user(uid)['name']\n",
    "users/store.py": "DB = {1: {'name': 'ada'}, 2: {'name': 'bob'}}\n\n\ndef fetch_user(uid):\n    return DB[uid]\n",
    "users/cli.py": "import sys\nfrom users.store import fetch_user\n\nif __name__ == '__main__':\n    print(fetch_user(int(sys.argv[1]))['name'])\n",
    "users/__init__.py": "",
    "tests/test_users.py": "import sys\nsys.path.insert(0, '.')\nfrom users.store import fetch_user\nfrom users.api import show\nassert fetch_user(1)['name'] == 'ada'\nassert show(2) == 'bob'\n",
    "README.md": "Call `fetch_user(uid)` to load a user; `fetch_user` raises KeyError for unknown ids.\n",
}


def setup_rename(root: Path) -> None:
    w(root, RENAME_FILES)


def check_rename(root: Path) -> bool:
    left = [f for f in root.rglob("*")
            if f.is_file() and f.suffix != ".pyc" and "fetch_user" in f.read_text(errors="replace")]
    return not left and passes(root, "python3", "tests/test_users.py") \
        and "get_user" in (root / "README.md").read_text()


def setup_debug(root: Path) -> None:
    w(root, {
        "paging.py": (
            "def page(items, number, size):\n"
            "    \"\"\"1-based page of items.\"\"\"\n"
            "    start = number * size\n"
            "    return items[start:start + size]\n"),
        "report.py": (
            "from paging import page\n\n\ndef first_page_titles(rows):\n"
            "    return [r['title'] for r in page(rows, 1, 2)]\n"),
        "test_report.py": (
            "from report import first_page_titles\n"
            "rows = [{'title': t} for t in 'abcde']\n"
            "assert first_page_titles(rows) == ['a', 'b'], first_page_titles(rows)\n"),
    })


def check_debug(root: Path) -> bool:
    ok = passes(root, "python3", "test_report.py")
    # Guard against "fixing" the symptom by changing the caller to page 0: the helper's
    # contract is 1-based, so page 2 of the same data must be the second slice.
    probe = ("from paging import page\nassert page(list('abcde'), 2, 2) == ['c', 'd']\n"
             "assert page(list('abcde'), 3, 2) == ['e']\n")
    code, _ = run(["python3", "-c", probe], root, 30)
    return ok and code == 0


TASKS = {
    "bugfix": (setup_bugfix, "calc.py has a bug in add(), see test_calc.py. Fix it and make sure the test passes.", check_bugfix),
    "spec": (setup_spec, "Implement what SPEC.md describes so that test_wordfreq.py passes. Run the test to confirm.", check_spec),
    "rename": (setup_rename, "Rename the function fetch_user to get_user everywhere in this project, including docs and tests. Run tests/test_users.py afterwards.", check_rename),
    "debug": (setup_debug, "python3 test_report.py fails. Find the root cause and fix it properly, then rerun the test.", check_debug),
}


# --------------------------------------------------------------------------- driver

def load_model(sid: str) -> float:
    """Force the router to load `sid`; return seconds. Raises on failure."""
    body = json.dumps({"model": sid, "max_tokens": 1,
                       "messages": [{"role": "user", "content": "hi"}]}).encode()
    req = urllib.request.Request(f"{ROUTER}/v1/chat/completions", body,
                                 {"Content-Type": "application/json"})
    t = time.time()
    urllib.request.urlopen(req, timeout=900).read()
    return time.time() - t


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--models", nargs="+", required=True, help="opencode model keys under providers.llama-cpp")
    ap.add_argument("--tasks", nargs="+", default=list(TASKS), choices=list(TASKS))
    ap.add_argument("--timeout", type=int, default=600, help="seconds per task")
    ap.add_argument("--out", type=Path, default=HERE / "opencode-agent-bench.json")
    ap.add_argument("--skip-done", action="store_true")
    ap.add_argument("--max-gb", type=float, default=26.0,
                    help="refuse to load a model whose files exceed this (see weights_gb)")
    ap.add_argument("--min-free-pct", type=int, default=20,
                    help="watchdog: abort and kill the model server below this free-memory %%")
    a = ap.parse_args()
    start_watchdog(a.min_free_pct)

    results = json.loads(a.out.read_text()) if a.out.exists() else []
    done = {(r["model"], r["task"]) for r in results}

    for key in a.models:
        todo = [t for t in a.tasks if not (a.skip_done and (key, t) in done)]
        if not todo:
            continue
        try:
            sid = server_id(key)
            gb = weights_gb(sid)
            if gb > a.max_gb:
                raise RuntimeError(f"{gb:.1f} GB of weights exceeds --max-gb {a.max_gb:.0f}; not loading")
            load_s = load_model(sid)
        except Exception as e:  # a model that will not even load is a result too
            print(f"{key}: LOAD FAILED: {e}", file=sys.stderr)
            results += [{"model": key, "task": t, "ok": False, "error": f"load: {e}"} for t in todo]
            a.out.write_text(json.dumps(results, indent=1))
            continue
        print(f"{key}: loaded in {load_s:.0f}s", flush=True)
        for t in todo:
            setup, prompt, check = TASKS[t]
            with tempfile.TemporaryDirectory(prefix=f"ocb-{key}-{t}-") as d:
                root = Path(d)
                setup(root)
                start = time.time()
                code, out = run(["opencode", "run", "--standalone", "--auto", "--format", "json",
                                 "-m", f"{PROVIDER}/{key}", prompt], root, a.timeout)
                wall = time.time() - start
                ok = check(root)
                rec = {"model": key, "task": t, "ok": ok, "wall_s": round(wall, 1),
                       "load_s": round(load_s, 1), "timed_out": code is None, "exit": code,
                       "tool_calls": len(re.findall(r'"type"\s*:\s*"tool', out)),
                       "tail": out[-600:]}
                results.append(rec)
                a.out.write_text(json.dumps(results, indent=1))
                print(f"  {t:7s} {'PASS' if ok else 'FAIL'} {wall:6.0f}s"
                      f"{' TIMEOUT' if code is None else ''}", flush=True)


if __name__ == "__main__":
    main()
