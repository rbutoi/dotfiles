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
    service state, no permission prompts, and nothing outside the dir is touched. A fresh
    private server is not always ready to route to LM Studio's models (`provider.no-route`),
    so those runs retry.
  - The model can edit every file in its dir, tests included, so the harness owns a
    copy of each test (`Task.judge`) and writes it back over whatever is on disk just
    before the check. Otherwise deleting an assert would score as a pass.
  - A task that exceeds the timeout counts as a failure; the wall time is still kept.
    opencode runs in its own process group so a timeout, or the watchdog, also stops
    the tools it spawned rather than orphaning them into a deleted temp dir.
  - One attempt per (model, task) at the server's default sampling. This is a smoke
    ranking, not a statistically powered benchmark: treat a one-task difference as noise.

Which machine
-------------
`--provider` names a provider in ~/.config/opencode/opencode.jsonc. The router URL, and
the ssh host that runs it, come from that provider's `baseURL`, so there is nothing to
keep in sync: a loopback URL is this machine, anything else is reached over ssh.

Two engines are driven. A llama.cpp router (any provider) takes its context size from the
Llama app's `ctx-size`, so the bench only asks it to load a model. LM Studio is the built-in
`lmstudio` provider; its models are listed in the opencode config like the others (a model
the config omits is used by its key). It loads at its own default context unless told
otherwise, so the bench unloads whatever is resident and loads each model explicitly through
LM Studio's REST API at that model's `limit.context` from the config, or `--lm-ctx`, keeping
runs comparable and the memory footprint known.

Storage speed
-------------
Models can live on different volumes (fast internal, slower external), which changes how
long a load takes but not how fast the loaded model runs. So each model's record carries
`storage`: the volume its files are on and the uncached sequential read speed of that
volume, measured once per volume per sweep by reading up to 1 GiB of a real model file with
the OS cache bypassed (`F_NOCACHE`), which would otherwise report RAM speed. Nothing is
written to the drive. The read can be served partly from memory when the file was read
recently (`F_NOCACHE` does not evict pages that are already resident), so a per-run figure far
above the volume's real speed is a cache hit; `--storage-only` on a cold file is the check.
LM Studio does not report where a model lives, so its volume is the
one holding its models folder, recorded with `scope: "models folder"`: it stands for the
pool, and assumes the whole pool sits on one tier.
`--storage-only` prints the speeds and exits, for checking a cable or port by itself.

Pausing
-------
A sweep runs for hours with models loading from whichever volume holds them. To unplug or
re-cable a drive without killing it, `touch` the pause file (default
~/.cache/opencode-agent-bench.pause): before starting the next model the sweep unloads
anything LM Studio has resident, so nothing is reading the drive, prints that it is paused,
and waits until the file is removed. It never pauses mid-model, so a model's tasks stay
comparable. The llama.cpp router unloads on its own idle timer, so for it a pause only
stops new loads.

Memory safeguards
-----------------
Loading a model too big for the machine does not fail, it swaps until the display
freezes (a ~30 GB Q8 model on a 48 GB laptop did). Two safeguards, both for a local
router only by default, because a remote server nobody sits at may struggle:

  --max-gb       refuse to load a model whose files exceed this (default 26; 0 = off)
  --min-free-pct watchdog: SIGKILL the model server and abort below this system-wide
                 free-memory percentage (default 20; 0 = off)

Both can be set explicitly for a remote host too; they then run over ssh.

Usage
-----
    opencode_agent_bench.py --models gpt-oss-20b qwen3.6-35b-a3b
    opencode_agent_bench.py --provider mac-studio-llama --models qwen3.8-27b gemma-4-31b
    opencode_agent_bench.py --models ... --tasks bugfix debug --timeout 600
Results are appended to the JSON file given by --out, one record per run, so an
interrupted sweep can be resumed with --skip-done. A model refused by the size guard is
not recorded, so raising the limit and rerunning picks it up.
"""

import argparse
import functools
import json
import os
import re
import shlex
import signal
import subprocess
import sys
import tempfile
import threading
import time
import urllib.request
from collections.abc import Callable
from dataclasses import dataclass
from pathlib import Path
from typing import ClassVar, NamedTuple
from urllib.parse import urlparse

# Runs on the machine that holds the models, possibly under the system python: 3.9-compatible.
READ_TEST = """
import fcntl, os, sys, time
fd = os.open(sys.argv[1], os.O_RDONLY)
fcntl.fcntl(fd, 48, 1)  # F_NOCACHE: measure the device, not the page cache
t = time.time(); n = 0
while n < 1 << 30:
    b = os.read(fd, 1 << 22)
    if not b:
        break
    n += len(b)
print(n / 1048576 / (time.time() - t))
"""

HERE = Path(__file__).parent
CONFIG = Path.home() / ".config/opencode/opencode.jsonc"
# Records written before the `provider` field existed all came from the local router.
LEGACY_PROVIDER = "llama-cpp"
LOOPBACK = {"127.0.0.1", "localhost", "::1"}
PAUSE_FILE = Path.home() / ".cache/opencode-agent-bench.pause"


# --------------------------------------------------------------------------- target

@dataclass(frozen=True)
class Target:
    """A model server a provider points at, and the machine that runs it.

    The base class holds what every engine shares: running commands on the host, reading
    memory and storage, and JSON over HTTP. What differs (how a model's size is found, how it
    is loaded and unloaded, whether the caller picks the context) is in LlamaTarget and
    LMStudioTarget.
    """
    provider: str
    router: str          # base URL without /v1
    host: str | None     # ssh name of the machine running it; None when it is this one

    # True when the caller picks the context size at load time (LM Studio); False when the
    # server's own config fixes it (llama.cpp's `ctx-size`).
    sets_context: ClassVar[bool] = False
    # True when opencode discovers the engine's models at startup and can lose a race to it.
    discovered: ClassVar[bool] = False
    # What a storage-speed figure describes: the model's own file, or only the folder it is in.
    storage_scope: ClassVar[str] = "model"

    def sh(self, cmd: list[str], check: bool = True) -> str:
        """Run a command on the machine that hosts the model server; return its stdout.

        The size guard and the memory watchdog must look at the machine that loads the
        model, not the one running opencode. Raises on a failed command, because the
        callers are safeguards: an unreadable memory figure must not read as "all fine".
        """
        if self.host:
            cmd = ["ssh", "-o", "BatchMode=yes", "-o", "ConnectTimeout=10", self.host,
                   shlex.join(cmd)]
        p = subprocess.run(cmd, capture_output=True, text=True)
        if check and p.returncode:
            raise RuntimeError(f"{shlex.join(cmd)} exited {p.returncode}: {p.stderr.strip()}")
        return p.stdout

    def free_pct(self) -> int:
        out = self.sh(["memory_pressure"])
        m = re.search(r"free percentage:\s*(\d+)%", out)
        if not m:
            raise RuntimeError(f"cannot parse memory_pressure output: {out[:200]!r}")
        return int(m.group(1))

    def _http(self, path: str, body: dict | None = None, timeout: int = 10) -> dict:
        data = None if body is None else json.dumps(body).encode()
        req = urllib.request.Request(self.router + path, data, {"Content-Type": "application/json"})
        with urllib.request.urlopen(req, timeout=timeout) as r:
            return json.load(r)

    @functools.cache
    def volume_of(self, path: str) -> str:
        """The mount point `path` lives on. The point can hold spaces, hence the split limit."""
        return self.sh(["df", "-P", path]).splitlines()[-1].split(None, 5)[-1]

    def read_speed(self, path: str) -> int:
        """Uncached sequential read speed of `path`, in MB/s."""
        return round(float(self.sh(["python3", "-c", READ_TEST, path])))

    def weights_gb(self, sid: str) -> float:
        """On-disk size of everything the server would load for `sid`."""
        raise NotImplementedError

    def model_file(self, sid: str) -> str:
        """A large file that stands for where `sid` is stored, to read-test."""
        raise NotImplementedError

    def load_model(self, sid: str, ctx: int) -> float:
        """Load `sid`; return seconds. Raises on failure."""
        raise NotImplementedError

    def kill_models(self) -> None:
        """Drop every loaded model, as fast as possible, from a thread that must not hang."""
        raise NotImplementedError

    def release(self) -> None:
        """Let go of whatever is loaded so a drive can be unplugged; nothing by default."""


class LlamaTarget(Target):
    """A llama.cpp router (the Llama app): it loads a model on the first request for it."""

    def _router_args(self, sid: str) -> list[str]:
        models = self._http("/v1/models")["data"]
        return next(m for m in models if m["id"] == sid)["status"]["args"]

    def weights_gb(self, sid: str) -> float:
        """Size of the model, draft and projector the router would load for `sid`.

        Loading is what exhausts memory, so this is checked before the load request. The
        Hugging Face cache stores each file as a symlink into a blob store, so `stat` must
        follow it (`-L`): a link's own size is ~100 bytes, which made the guard read 0 GB
        and wave through every model.
        """
        args = self._router_args(sid)
        paths = [args[i + 1] for i, a in enumerate(args)
                 if a in ("--model", "--model-draft", "--mmproj", "--spec-draft-model")]
        return sum(int(s) for s in self.sh(["stat", "-L", "-f", "%z", *paths]).split()) / 1e9

    def model_file(self, sid: str) -> str:
        args = self._router_args(sid)
        return args[args.index("--model") + 1]

    def load_model(self, sid: str, ctx: int) -> float:
        """The context comes from the Llama app's `ctx-size`, so `ctx` is not used."""
        t = time.time()
        self._http("/v1/chat/completions", {"model": sid, "max_tokens": 1,
                                            "messages": [{"role": "user", "content": "hi"}]}, timeout=900)
        return time.time() - t

    def kill_models(self) -> None:
        """SIGKILL every model instance, leaving the router up.

        The router spawns each instance with `--alias`; it does not carry that flag
        itself. SIGKILL, not SIGTERM: an instance still mapping its weights ignored
        SIGTERM and kept running. The `[l]` keeps the pattern from matching the remote
        shell that carries it as an argument, which would kill the ssh session instead.
        """
        self.sh(["pkill", "-9", "-f", "[l]lama serve .*--alias"], check=False)


class LMStudioTarget(Target):
    """LM Studio, driven through its REST API rather than the `lms` CLI.

    The REST routes are needed anyway for sizes and for loading at a given context, and
    `lms` lives in a home-relative path that `sh` would quote so it no longer expands.
    """
    sets_context = True
    discovered = True
    storage_scope = "models folder"

    def _models(self) -> list[dict]:
        return self._http("/api/v1/models")["models"]

    def _post(self, route: str, body: dict, timeout: int = 900) -> dict:
        return self._http(f"/api/v1/models/{route}", body, timeout)

    def unload_all(self, timeout: int = 900) -> None:
        """Unload every model, so one model's weights never sit beside the next's."""
        for m in self._models():
            for inst in m.get("loaded_instances", []):
                self._post("unload", {"instance_id": inst.get("id") or inst["identifier"]}, timeout)

    def weights_gb(self, sid: str) -> float:
        return next(m for m in self._models() if m["key"] == sid)["size_bytes"] / 1e9

    @functools.cache
    def _pool_file(self) -> str:
        """The first large file under LM Studio's models folder, found once per run."""
        folder = json.loads(self.sh(["sh", "-c", "cat ~/.lmstudio/settings.json"]))["downloadsFolder"]
        found = self.sh(["find", "-L", folder, "-type", "f", "-size", "+1G"]).splitlines()
        if not found:
            raise RuntimeError(f"no file over 1 GiB under {folder}")
        return found[0]

    def model_file(self, sid: str) -> str:
        """LM Studio does not say where a model lives and its folder can mix volumes through
        symlinks, so this stands for the pool, not for `sid`; the record says so (`scope`)."""
        return self._pool_file()

    def load_model(self, sid: str, ctx: int) -> float:
        self.unload_all()
        t = time.time()
        self._post("load", {"model": sid, "context_length": ctx})
        return time.time() - t

    def kill_models(self) -> None:
        """Unload through the API, but bounded: this runs when the machine is swapping, which is
        when an HTTP call is least likely to return, and the sweep must still abort."""
        try:
            self.unload_all(timeout=5)
        except Exception:
            pass

    def release(self) -> None:
        self.unload_all()


def wait_while_paused(pause_file: Path, t: Target) -> None:
    """Between models: if `pause_file` exists, release the drive and block until it is gone."""
    if not pause_file.exists():
        return
    t.release()
    print(f"paused (nothing is loading); remove {pause_file} to continue", flush=True)
    while pause_file.exists():
        time.sleep(5)
    print("resumed", flush=True)


def load_config() -> dict:
    # opencode's config is JSONC; whole-line comments are the only kind this file uses.
    return json.loads(re.sub(r"^\s*//.*$", "", CONFIG.read_text(), flags=re.M))


def target_for(cfg: dict, provider: str) -> Target:
    url = urlparse(cfg["providers"][provider]["settings"]["baseURL"])
    host = None if url.hostname in LOOPBACK else url.hostname
    # `lmstudio` is opencode's built-in id for LM Studio; any other provider here is a llama.cpp router.
    engine = LMStudioTarget if provider == "lmstudio" else LlamaTarget
    return engine(provider, f"{url.scheme}://{url.netloc}", host)


# --------------------------------------------------------------------------- processes

_running: set[subprocess.Popen] = set()


def kill_running() -> None:
    for p in list(_running):
        try:
            os.killpg(p.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass


def run(cmd: list[str], cwd: Path, timeout: int) -> tuple[int | None, str]:
    """Run `cmd` in its own process group; (None, output) if it timed out."""
    p = subprocess.Popen(cmd, cwd=cwd, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
                         text=True, start_new_session=True)
    _running.add(p)
    try:
        out, _ = p.communicate(timeout=timeout)
        return p.returncode, out
    except subprocess.TimeoutExpired:
        os.killpg(p.pid, signal.SIGKILL)
        out, _ = p.communicate()
        return None, out
    finally:
        _running.discard(p)


def start_watchdog(t: Target, floor: int) -> None:
    """Kill the model server and the whole sweep if system-wide free memory falls below
    `floor` percent. A model that is too big for the machine freezes the whole display
    (no chance to Ctrl-C), so the only reliable response is to drop the model from a
    thread that keeps running while the main thread is blocked in a load request.
    """
    t.free_pct()  # fail now, loudly, if memory cannot be read; a blind watchdog is worse than none

    def watch() -> None:
        while True:
            time.sleep(2)
            try:
                low = t.free_pct() < floor
            except RuntimeError:
                continue  # a dropped ssh connection must not end the watchdog
            if low:
                try:
                    t.kill_models()
                except Exception:
                    pass  # the sweep must still abort whatever the unload did
                kill_running()
                print(f"WATCHDOG: free memory under {floor}%, killed model server; aborting",
                      file=sys.stderr, flush=True)
                os._exit(2)

    threading.Thread(target=watch, daemon=True).start()


# --------------------------------------------------------------------------- tasks

def w(root: Path, files: dict[str, str]) -> None:
    for name, body in files.items():
        p = root / name
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text(body)


def passes(root: Path, *argv: str) -> bool:
    code, _ = run(list(argv), root, 60)
    return code == 0


def runs(*tests: str) -> Callable[[Path], bool]:
    """A check that is simply 'these test scripts all exit 0'."""
    return lambda root: all(passes(root, "python3", t) for t in tests)


class Task(NamedTuple):
    files: dict[str, str]                # the fixture the model starts from
    judge: dict[str, str]                # harness-owned files, rewritten just before the check
    prompt: str
    check: Callable[[Path], bool]


CALC_TEST = {"test_calc.py": "from calc import add\nassert add(2, 3) == 5\nassert add(-1, 1) == 0\n"}

WORDFREQ_TEST = {"test_wordfreq.py": (
    "from wordfreq import top_words\n"
    "assert top_words('the cat. The dog! the END', 2) == [('the', 3), ('cat', 1)]\n"
    "assert top_words(\"Don't stop; don't STOP\", 5) == [(\"don't\", 2), ('stop', 2)]\n"
    "assert top_words('b a b a c', 3) == [('a', 2), ('b', 2), ('c', 1)]\n"
    "assert top_words('x y z', 0) == []\n"
    "assert top_words('', 3) == []\n")}

DEBUG_TESTS = {
    "test_report.py": (
        "from report import first_page_titles\n"
        "rows = [{'title': t} for t in 'abcde']\n"
        "assert first_page_titles(rows) == ['a', 'b'], first_page_titles(rows)\n"),
    # Not shown to the model. The helper's contract is 1-based pages, so passing
    # test_report.py by changing the caller to page 0 must still fail here.
    "test_paging.py": (
        "from paging import page\n"
        "assert page(list('abcde'), 2, 2) == ['c', 'd']\n"
        "assert page(list('abcde'), 3, 2) == ['e']\n"),
}

RENAME_FILES = {
    "users/api.py": "from users.store import fetch_user\n\n\ndef show(uid):\n    return fetch_user(uid)['name']\n",
    "users/store.py": "DB = {1: {'name': 'ada'}, 2: {'name': 'bob'}}\n\n\ndef fetch_user(uid):\n    return DB[uid]\n",
    "users/cli.py": "import sys\nfrom users.store import fetch_user\n\nif __name__ == '__main__':\n    print(fetch_user(int(sys.argv[1]))['name'])\n",
    "users/__init__.py": "",
    "tests/test_users.py": "import sys\nsys.path.insert(0, '.')\nfrom users.store import fetch_user\nfrom users.api import show\nassert fetch_user(1)['name'] == 'ada'\nassert show(2) == 'bob'\n",
    "README.md": "Call `fetch_user(uid)` to load a user; `fetch_user` raises KeyError for unknown ids.\n",
}
# The same test after a correct rename. It is judge-owned, so the model cannot pass by
# editing the test instead of the code.
RENAMED_TEST: dict[str, str] = {"tests/test_users.py": RENAME_FILES["tests/test_users.py"].replace("fetch_user", "get_user")}


def check_rename(root: Path) -> bool:
    # Only source and docs: a pycache or editor swap file is not a leftover reference.
    left = any("fetch_user" in f.read_text(errors="replace")
               for f in root.rglob("*") if f.is_file() and f.suffix in (".py", ".md"))
    readme = root / "README.md"
    return (not left and readme.is_file() and "get_user" in readme.read_text()
            and passes(root, "python3", "tests/test_users.py"))


TASKS = {
    "bugfix": Task(
        {**CALC_TEST, "calc.py": "def add(a, b):\n    return a - b\n"}, CALC_TEST,
        "calc.py has a bug in add(), see test_calc.py. Fix it and make sure the test passes.",
        runs("test_calc.py")),
    "spec": Task(
        {**WORDFREQ_TEST, "SPEC.md": (
            "# wordfreq\n\nCreate `wordfreq.py` exposing `top_words(text: str, n: int) -> list[tuple[str, int]]`.\n\n"
            "- Words are runs of letters and apostrophes; everything else separates words.\n"
            "- Matching is case-insensitive and results are lowercase.\n"
            "- Return the `n` most frequent words, most frequent first.\n"
            "- Ties are broken alphabetically.\n- `n <= 0` returns `[]`.\n")}, WORDFREQ_TEST,
        "Implement what SPEC.md describes so that test_wordfreq.py passes. Run the test to confirm.",
        runs("test_wordfreq.py")),
    "rename": Task(
        RENAME_FILES, RENAMED_TEST,
        "Rename the function fetch_user to get_user everywhere in this project, including docs and tests. Run tests/test_users.py afterwards.",
        check_rename),
    "debug": Task(
        {"test_report.py": DEBUG_TESTS["test_report.py"],
         "paging.py": (
             "def page(items, number, size):\n"
             "    \"\"\"1-based page of items.\"\"\"\n"
             "    start = number * size\n"
             "    return items[start:start + size]\n"),
         "report.py": (
             "from paging import page\n\n\ndef first_page_titles(rows):\n"
             "    return [r['title'] for r in page(rows, 1, 2)]\n")}, DEBUG_TESTS,
        "python3 test_report.py fails. Find the root cause and fix it properly, then rerun the test.",
        runs("test_report.py", "test_paging.py")),
}


def run_task(t: Target, key: str, name: str, timeout: int) -> dict:
    task = TASKS[name]
    # LM Studio model keys hold slashes, which would make the prefix a path into a missing directory.
    with tempfile.TemporaryDirectory(prefix=f"ocb-{key.replace('/', '_')}-{name}-") as d:
        root = Path(d)
        w(root, task.files)
        # A fresh `--standalone` server can answer before it is ready to route to LM Studio's
        # models, which fail instantly with `provider.no-route`, even when the config lists them
        # (1 run in 4 in a test). Retry, timing only the attempt that counts. The alternative,
        # opencode's background service, is the desktop app's own server: it would put
        # benchmark sessions in the user's app.
        for retries in range(8):
            start = time.time()
            code, out = run(["opencode", "run", "--standalone", "--auto", "--format", "json",
                             "-m", f"{t.provider}/{key}", task.prompt], root, timeout)
            if not t.discovered or "provider.no-route" not in out:
                break
            time.sleep(3)
        wall = time.time() - start
        w(root, task.judge)
        check_ok = task.check(root)
    # A run that had to be killed did not finish, whatever state it left the files in: an agent
    # that never stops leaves the user waiting. `check_ok` keeps whether the files were right.
    ok = check_ok and code is not None
    return {"provider": t.provider, "model": key, "task": name, "ok": ok, "check_ok": check_ok,
            "wall_s": round(wall, 1), "timed_out": code is None, "exit": code, "route_retries": retries,
            "tool_calls": len(re.findall(r'"type"\s*:\s*"tool', out)), "tail": out[-600:]}


# --------------------------------------------------------------------------- driver

def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--provider", default=LEGACY_PROVIDER,
                    help="opencode provider key; picks the router and machine (default: %(default)s)")
    ap.add_argument("--models", nargs="+", required=True, help="opencode model keys under the provider")
    ap.add_argument("--tasks", nargs="+", default=list(TASKS), choices=list(TASKS))
    ap.add_argument("--timeout", type=int, default=600, help="seconds per task")
    ap.add_argument("--out", type=Path, default=HERE / "opencode-agent-bench.json")
    ap.add_argument("--skip-done", action="store_true",
                    help="skip (provider, model, task) results already recorded; a failed load does not count")
    ap.add_argument("--pause-file", type=Path, default=PAUSE_FILE,
                    help="while this file exists, wait between models with nothing loaded (default: %(default)s)")
    ap.add_argument("--storage-only", action="store_true",
                    help="measure each model's storage read speed, print it, and exit without benchmarking")
    ap.add_argument("--lm-ctx", type=int,
                    help="context length to load LM Studio models with (default: each model's "
                         "`limit.context` in the opencode config, so the two cannot disagree)")
    ap.add_argument("--max-gb", type=float,
                    help="refuse to load a model whose files exceed this; 0 = off "
                         "(default: 26 for a local router, off for a remote one)")
    ap.add_argument("--min-free-pct", type=int,
                    help="watchdog: abort and kill the model server below this free-memory %%; 0 = off "
                         "(default: 20 for a local router, off for a remote one)")
    a = ap.parse_args()

    cfg = load_config()
    t = target_for(cfg, a.provider)
    models = cfg["providers"][a.provider].get("models", {})  # a model the config omits is used by its key

    def sid_of(key: str) -> str:
        return models.get(key, {}).get("modelID", key)

    def ctx_of(key: str) -> int:
        return a.lm_ctx or models.get(key, {}).get("limit", {}).get("context", 65536)

    speeds: dict[str, dict] = {}  # volume -> read speed, measured once per volume per run

    def storage_of(sid: str) -> dict:
        try:
            f = t.model_file(sid)
            vol = t.volume_of(f)
            if vol not in speeds:
                speeds[vol] = {"volume": vol, "read_mb_s": t.read_speed(f), "scope": t.storage_scope}
            return speeds[vol]
        except Exception as e:  # a failed measurement must not stop the benchmark
            return {"error": str(e)}

    if a.storage_only:
        for key in a.models:
            print(f"{key:40s} {storage_of(sid_of(key))}")
        return

    # The safeguards exist because a model too big for a laptop freezes its display; a remote
    # server nobody sits at is allowed to struggle, so they default to off there.
    local = t.host is None
    max_gb = a.max_gb if a.max_gb is not None else (26.0 if local else 0)
    min_free = a.min_free_pct if a.min_free_pct is not None else (20 if local else 0)
    if min_free:
        start_watchdog(t, min_free)

    results = json.loads(a.out.read_text()) if a.out.exists() else []
    done = {(r.get("provider", LEGACY_PROVIDER), r["model"], r["task"]) for r in results
            if "error" not in r}  # a load failure is retried, not remembered

    def save() -> None:
        a.out.write_text(json.dumps(results, indent=1))

    for key in a.models:
        todo = [n for n in a.tasks if not (a.skip_done and (a.provider, key, n) in done)]
        if not todo:
            continue
        wait_while_paused(a.pause_file, t)
        sid = sid_of(key)
        storage = storage_of(sid)
        ctx = ctx_of(key)
        try:
            if max_gb and (gb := t.weights_gb(sid)) > max_gb:
                print(f"{key}: skipped, {gb:.1f} GB of weights exceeds --max-gb {max_gb:g}", file=sys.stderr)
                continue
            load_s = t.load_model(sid, ctx)
        except Exception as e:  # a model that will not even load is a result too
            print(f"{key}: LOAD FAILED: {e}", file=sys.stderr)
            results += [{"provider": a.provider, "model": key, "task": n, "ok": False,
                         "error": f"load: {e}"} for n in todo]
            save()
            continue
        where = f" from {storage['volume']} ({storage['read_mb_s']} MB/s)" if "read_mb_s" in storage else ""
        print(f"{key}: loaded in {load_s:.0f}s{where}", flush=True)
        for n in todo:
            rec = run_task(t, key, n, a.timeout)
            rec["load_s"] = round(load_s, 1)
            rec["storage"] = storage
            if t.sets_context:
                rec["ctx"] = ctx
            results.append(rec)
            save()
            print(f"  {n:7s} {'PASS' if rec['ok'] else 'FAIL'} {rec['wall_s']:6.0f}s"
                  f"{' TIMEOUT' if rec['timed_out'] else ''}", flush=True)


if __name__ == "__main__":
    main()
