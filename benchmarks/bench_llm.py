#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""Benchmark one model across inference stacks on the Mac Studio, one arm at a time.

An *arm* is a (server, model file, speculative-decoding setting) combination. The
driver brings an arm up on the remote host, streams the same prompts at it from
here, tears it down, and moves on. Results go to a JSON file plus a markdown table.

    benchmarks/bench_llm.py list
    benchmarks/bench_llm.py run lms-mlx8 llama-q8 llama-q8-mtp      # chosen arms
    benchmarks/bench_llm.py run --reps 5 --out benchmarks/foo.json all

It lives here, not in `.local/bin`, because it is a one-off study rather than an everyday
utility; run it by path.

Design notes (the reasons, since the numbers are only as good as the method):

* **One model resident at a time.** The 64 GB machine holds one ~29 GB 27B model plus
  KV cache, not two. Arms are therefore strictly sequential, and `up()` first evicts
  everything an earlier arm could have left behind (LM Studio instances, our own
  llama-server). A second resident model would swap and poison the next arm.
* **llama.cpp arms are our own `llama serve` processes, not the Llama app's router on
  :9931.** The router takes its flags from the app-generated models.ini, which says
  `spec-type = draft-mtp` and a 131072 context; flipping speculation off or matching
  LM Studio's context would mean editing the app's config. A private instance gets
  identical flags per arm and leaves the app alone. `llama-router` is kept as a sanity
  arm against the real :9931 endpoint with the app's own settings.
* **Same context (32768) everywhere**, since KV size changes memory pressure.
* **Thinking is off** for both servers (`reasoning_effort: none` for LM Studio, which
  ignores `chat_template_kwargs`; `enable_thinking=false` for llama.cpp). Qwen3.8 thinks
  by default and thinking traces vary wildly in length, which would swamp the speed
  signal. Prompt-token counts are compared across arms to catch a template mismatch.
* **temperature 0**, so speculative and plain runs generate the same text and acceptance
  rates are comparable. Spec decoding changes speed, not (greedy) output.
* **A nonce opens every prompt** so neither server can serve the prefix from its prompt
  cache; otherwise repetitions 2..n of the long-prompt test measure the cache.
* **One discarded warm-up request per arm.** The first request after a load pays Metal
  kernel/graph compilation (seen as a multi-second TTFT on a 29-token prompt).
* **Client-side timing from a streamed response**, identical for every server: TTFT is
  request-sent to first content chunk; decode speed is (completion_tokens - 1) over
  first-to-last chunk. llama.cpp's own `timings` (draft tokens proposed/accepted) are
  recorded alongside when present; LM Studio exposes no acceptance stats on its
  OpenAI-compatible endpoint.

LM Studio MLX and speculative decoding (found by reading the engine, mlx-llm 1.13.1):
`lms load --speculative-draft-mtp` is accepted for an MLX model but does nothing: the
bundled mlx-lm `qwen3_5.py` drops every `mtp.*` weight in `sanitize()`, the published MLX
checkpoints contain none, and the engine's only speculative path is classic draft-model
decoding, which `is_speculative_decoding_supported()` allows for a plain `ModelKit`
only. A checkpoint with `vision_config` (all Qwen3.8 builds) is loaded as a
`BatchedVisionModelKit`, whose `load_draft_model` raises "not currently supported for
batched vision models". So LM Studio cannot speculate on this model at all today.

MLX *can* speculate on it outside LM Studio: mlx-vlm implements MTP through a separate
drafter checkpoint (`mlx-community/Qwen3.8-27B-MTP-8bit`, ~450 MB, paired with the
8-bit target). The `mlxvlm-*` arms run `benchmarks/mlx_vlm_serve.py` under `uv run`, the
same MLX stack with and without that drafter, to show what LM Studio is leaving on the
table and to separate "MLX vs GGUF" from "speculation vs none".
"""

from __future__ import annotations

import argparse
import json
import statistics
import subprocess
import sys
import time
import urllib.error
import urllib.request
import uuid
from dataclasses import dataclass, field
from datetime import date
from pathlib import Path

HOST = "radus-mac-studio.local"
# Timestamps remote server logs so a second run of the same arm doesn't overwrite the first.
RUN_ID = time.strftime("%Y%m%d-%H%M%S")
LMS = "~/.lmstudio/bin/lms"
LLAMA = "~/.llama-app/llama"
LLAMA_PORT = 9940
MLX_PORT = 9941
UV = "/opt/homebrew/bin/uv"  # not on PATH for non-interactive ssh
MLX_VLM = "mlx-vlm==0.7.8"   # LM Studio bundles 0.7.3; this is the nearest release on PyPI
BENCH_DIR = Path(__file__).resolve().parent
CTX = 32768

HF = "~/.cache/huggingface/hub"
QWEN_GGUF_DIR = f"{HF}/models--ggml-org--Qwen3.8-27B-GGUF/snapshots"
# The dflash draft lives in a newer snapshot than the main model and MTP draft.
QWEN_GGUF = f"$(ls -1 {QWEN_GGUF_DIR}/*/Qwen3.8-27B-Q8_0.gguf | head -1)"
QWEN_MTP = f"$(ls -1 {QWEN_GGUF_DIR}/*/mtp-Qwen3.8-27B-Q8_0.gguf | head -1)"
QWEN_DFLASH = f"$(ls -1 {QWEN_GGUF_DIR}/*/dflash-Qwen3.8-27B-Q8_0.gguf | head -1)"
MLX_TARGET = "~/.lmstudio/models/mlx-community/Qwen3.8-27B-8bit"
MLX_DRAFTER = f"$(ls -d {HF}/models--mlx-community--Qwen3.8-27B-MTP-8bit/snapshots/* | head -1)"


def ssh(cmd: str, check: bool = True, timeout: int = 600) -> str:
    r = subprocess.run(
        ["ssh", "-o", "BatchMode=yes", HOST, cmd],
        capture_output=True, text=True, timeout=timeout,
    )
    if check and r.returncode != 0:
        raise RuntimeError(f"ssh failed ({r.returncode}): {cmd}\n{r.stderr or r.stdout}")
    return r.stdout


def get_json(url: str, timeout: float = 10) -> dict:
    with urllib.request.urlopen(url, timeout=timeout) as r:
        return json.load(r)


def wait_for(url: str, timeout: int = 420) -> None:
    deadline = time.time() + timeout
    while time.time() < deadline:
        try:
            urllib.request.urlopen(url, timeout=5).read()
            return
        except (urllib.error.URLError, OSError):
            time.sleep(3)
    raise TimeoutError(url)


@dataclass
class Arm:
    name: str
    desc: str
    base: str                      # http://host:port
    model: str                     # model id sent in requests
    extra_body: dict               # per-request params that turn thinking off
    start: str                     # remote shell command; empty if nothing to start
    ready_url: str = ""
    teardown: str = ""
    push: tuple[Path, str] | None = None   # (local file, remote path) copied before start
    pid: str = field(default="", init=False)


LMS_BODY = {"reasoning_effort": "none"}
LLAMA_BODY = {"chat_template_kwargs": {"enable_thinking": False}}


def lms_arm(name: str, desc: str, key: str, *load_flags: str) -> Arm:
    ident = f"bench-{name}"
    return Arm(
        name, desc, f"http://{HOST}:1234", ident, LMS_BODY,
        f"{LMS} load {key} --identifier {ident} -c {CTX} -y {' '.join(load_flags)}",
        teardown=f"{LMS} unload --all",
    )


def llama_arm(name: str, desc: str, *flags: str) -> Arm:
    log = f"/tmp/bench-llama-{name}-{RUN_ID}.log"
    cmd = (
        f"nohup {LLAMA} serve --host 0.0.0.0 --port {LLAMA_PORT} --jinja --alias bench "
        f"--ctx-size {CTX} --fit-target 1024 --ubatch-size 2048 "
        f"--model {QWEN_GGUF} {' '.join(flags)} > {log} 2>&1 & echo $!"
    )
    return Arm(
        name, desc, f"http://{HOST}:{LLAMA_PORT}", "bench", LLAMA_BODY, cmd,
        ready_url=f"http://{HOST}:{LLAMA_PORT}/health",
    )


def mlx_vlm_arm(name: str, desc: str, *flags: str) -> Arm:
    log = f"/tmp/bench-mlxvlm-{name}-{RUN_ID}.log"
    remote = "/tmp/bench_mlx_vlm_serve.py"
    cmd = (
        f"nohup {UV} run --quiet --python 3.11 --with {MLX_VLM} {remote} "
        f"--model {MLX_TARGET} --port {MLX_PORT} {' '.join(flags)} > {log} 2>&1 & echo $!"
    )
    return Arm(
        name, desc, f"http://{HOST}:{MLX_PORT}", "bench", LLAMA_BODY, cmd,
        ready_url=f"http://{HOST}:{MLX_PORT}/health",
        push=(BENCH_DIR / "mlx_vlm_serve.py", remote),
    )


ARMS: dict[str, Arm] = {a.name: a for a in [
    lms_arm("lms-mlx8", "LM Studio, MLX 8-bit affine, no speculation", "qwen/qwen3.8-27b"),
    lms_arm("lms-mxfp8", "LM Studio, MLX MXFP8, no speculation", "qwen3.8-27b@mxfp8"),
    lms_arm("lms-mlx8-mtp-flag",
            "LM Studio, MLX 8-bit with --speculative-draft-mtp (accepted, expected no-op)",
            "qwen/qwen3.8-27b", "--speculative-draft-mtp", "--speculative-draft-max-tokens 3"),
    llama_arm("llama-q8", "llama.cpp, GGUF Q8_0, no speculation"),
    llama_arm("llama-q8-mtp", "llama.cpp, GGUF Q8_0, MTP draft, n-max 3",
              f"--spec-type draft-mtp --spec-draft-model {QWEN_MTP} --spec-draft-n-max 3"),
    llama_arm("llama-q8-dflash", "llama.cpp, GGUF Q8_0, DFlash draft, n-max 7",
              f"--spec-type draft-dflash --spec-draft-model {QWEN_DFLASH} --spec-draft-n-max 7"),
    mlx_vlm_arm("mlxvlm-8bit", "mlx-vlm via uv, MLX 8-bit affine, no speculation"),
    mlx_vlm_arm("mlxvlm-8bit-mtp", "mlx-vlm via uv, MLX 8-bit affine + MTP drafter (8-bit)",
                f"--draft {MLX_DRAFTER}"),
    Arm("llama-router", "llama.cpp app router on :9931 as configured (MTP + --spec-default, ctx 131072). "
        "--spec-default adds a cross-request n-gram cache, so repeated identical greedy "
        "prompts (reps 2+) replay earlier output at inflated speed; read rep 1 only",
        f"http://{HOST}:9931", "ggml-org/Qwen3.8-27B-GGUF:Q8_0", LLAMA_BODY, "",
        ready_url=f"http://{HOST}:9931/v1/models"),
]}


def evict_everything() -> None:
    """Free the machine for the next arm: LM Studio instances, our llama-server, and the
    Llama app router's model (it keeps one instance resident for 15 minutes when idle)."""
    ssh(f"{LMS} unload --all >/dev/null 2>&1; "
        f"pkill -f 'llama serve --host 0.0.0.0 --port {LLAMA_PORT}'; "
        f"pkill -f bench_mlx_vlm_serve.py; true", check=False)
    try:
        for m in get_json(f"http://{HOST}:9931/v1/models")["data"]:
            if m.get("status", {}).get("value") == "loaded":
                req = urllib.request.Request(
                    f"http://{HOST}:9931/models/unload", json.dumps({"model": m["id"]}).encode(),
                    {"content-type": "application/json"})
                urllib.request.urlopen(req, timeout=60).read()
    except (urllib.error.URLError, OSError, KeyError):
        pass
    time.sleep(5)  # let the kernel reclaim the pages before the next load


def up(arm: Arm) -> None:
    evict_everything()
    if arm.push:
        subprocess.run(["scp", "-q", str(arm.push[0]), f"{HOST}:{arm.push[1]}"], check=True)
    if arm.start:
        arm.pid = ssh(arm.start, timeout=900).strip().splitlines()[-1]
    if arm.ready_url:
        wait_for(arm.ready_url)


def down(arm: Arm) -> None:
    if arm.teardown:
        ssh(arm.teardown, check=False)
    evict_everything()


# --- prompts -----------------------------------------------------------------

EDIT_SNIPPET = '''\
class RingBuffer:
    """Fixed-capacity FIFO that overwrites the oldest item when full."""

    def __init__(self, capacity: int) -> None:
        if capacity <= 0:
            raise ValueError("capacity must be positive")
        self._items: list[object] = [None] * capacity
        self._capacity = capacity
        self._start = 0
        self._size = 0

    def __len__(self) -> int:
        return self._size

    def push(self, item: object) -> None:
        end = (self._start + self._size) % self._capacity
        self._items[end] = item
        if self._size == self._capacity:
            self._start = (self._start + 1) % self._capacity
        else:
            self._size += 1

    def pop(self) -> object:
        if self._size == 0:
            raise IndexError("pop from empty RingBuffer")
        item = self._items[self._start]
        self._items[self._start] = None
        self._start = (self._start + 1) % self._capacity
        self._size -= 1
        return item

    def peek(self) -> object:
        if self._size == 0:
            raise IndexError("peek from empty RingBuffer")
        return self._items[self._start]

    def clear(self) -> None:
        self._items = [None] * self._capacity
        self._start = 0
        self._size = 0
'''


def long_document() -> str:
    """Real text for the prefill test (~26k chars of Python, roughly 7k tokens).

    A frozen file, not the live contents of some directory, so every run of every arm
    prefills the same text and later reruns stay comparable with earlier results."""
    return (BENCH_DIR / "longprompt-corpus.txt").read_text()


PROMPTS = {
    # name: (prompt builder, max_tokens). Builders get a nonce so no prompt cache can hit.
    "code": (lambda n: f"[{n}]\nWrite a Python implementation of an LRU cache with type hints, "
                       "docstrings and a short pytest suite.", 384),
    "prose": (lambda n: f"[{n}]\nExplain how speculative decoding speeds up LLM inference and "
                        "when it fails to help. Plain English, a few paragraphs.", 384),
    "edit": (lambda n: f"[{n}]\nRename the class `RingBuffer` to `BoundedQueue` and `peek` to "
                       "`front`. Output the complete updated file in one code block and "
                       f"nothing else.\n\n```python\n{EDIT_SNIPPET}```", 400),
    # The user's own question (benchmarks/k8s-rbac-prompt.txt): short prompt, long open-ended
    # answer, so it isolates sustained decode on prose-like technical text.
    "k8s-rbac": (lambda n: f"[{n}]\n{(BENCH_DIR / 'k8s-rbac-prompt.txt').read_text()}", 512),
    "longprompt": (lambda n: f"[{n}]\nBelow are several Python scripts. In three sentences, say "
                             f"what they have in common.\n\n{long_document()}", 128),
}


# --- measuring ----------------------------------------------------------------

def one_request(arm: Arm, prompt: str, max_tokens: int) -> dict:
    body = {
        "model": arm.model, "stream": True, "stream_options": {"include_usage": True},
        "messages": [{"role": "user", "content": prompt}],
        "max_tokens": max_tokens, "temperature": 0, **arm.extra_body,
    }
    req = urllib.request.Request(
        f"{arm.base}/v1/chat/completions", json.dumps(body).encode(),
        {"content-type": "application/json"})
    t0 = time.perf_counter()
    first = last = None
    text, usage, timings = [], {}, {}
    with urllib.request.urlopen(req, timeout=900) as resp:
        for raw in resp:
            line = raw.decode().strip()
            if not line.startswith("data:") or line.endswith("[DONE]"):
                continue
            j = json.loads(line[5:])
            usage = j.get("usage") or usage
            timings = j.get("timings") or timings
            for c in j.get("choices", []):
                d = c.get("delta", {})
                piece = d.get("content") or d.get("reasoning_content")
                if piece:
                    now = time.perf_counter()
                    first = first or now
                    last = now
                    text.append(d.get("content") or "")
    if first is None or last is None:
        raise RuntimeError("no content streamed")
    n = usage.get("completion_tokens", 0)
    decode_s = max(last - first, 1e-9)
    out = {
        "ttft_s": first - t0,
        "decode_tps": (n - 1) / decode_s,
        "prompt_tokens": usage.get("prompt_tokens"),
        "completion_tokens": n,
        "text": "".join(text),  # full completion, kept for later quality/equivalence checks
    }
    if timings:  # llama.cpp only
        out["server_prompt_tps"] = timings.get("prompt_per_second")
        out["server_decode_tps"] = timings.get("predicted_per_second")
        drafted, accepted = timings.get("draft_n"), timings.get("draft_n_accepted")
        if drafted:
            out["draft_n"], out["draft_accepted"] = drafted, accepted
            out["accept_rate"] = accepted / drafted
    return out


def run_arm(arm: Arm, reps: int, only: list[str]) -> dict:
    print(f"\n== {arm.name}: {arm.desc}", flush=True)
    up(arm)
    try:
        print("   warm-up", flush=True)
        one_request(arm, PROMPTS["code"][0](uuid.uuid4().hex[:8]), 32)
        results: dict[str, list[dict]] = {}
        for name in only:
            build, max_tokens = PROMPTS[name]
            results[name] = []
            for i in range(reps):
                r = one_request(arm, build(uuid.uuid4().hex[:8]), max_tokens)
                results[name].append(r)
                extra = f" accept={r['accept_rate']:.0%}" if "accept_rate" in r else ""
                print(f"   {name:10s} #{i + 1} ttft={r['ttft_s']:.2f}s "
                      f"decode={r['decode_tps']:.1f} tok/s ({r['completion_tokens']} tok, "
                      f"prompt {r['prompt_tokens']}){extra}", flush=True)
        return {"desc": arm.desc, "prompts": results}
    finally:
        down(arm)


def med(rows: list[dict], key: str) -> float | None:
    vals = [r[key] for r in rows if r.get(key) is not None]
    return statistics.median(vals) if vals else None


def table(results: dict, prompts: list[str]) -> str:
    lines = []
    for metric, key, fmt in [("Decode tok/s (median)", "decode_tps", "{:.1f}"),
                             ("TTFT seconds (median)", "ttft_s", "{:.2f}"),
                             ("Draft acceptance (median)", "accept_rate", "{:.0%}")]:
        rows = []
        for arm, res in results.items():
            cells = []
            for p in prompts:
                v = med(res["prompts"].get(p, []), key)
                cells.append("–" if v is None else fmt.format(v))
            if not all(c == "–" for c in cells):
                rows.append(f"| {arm} | " + " | ".join(cells) + " |")
        if rows:
            lines += [f"\n**{metric}**\n", "| arm | " + " | ".join(prompts) + " |",
                      "|---|" + "---|" * len(prompts), *rows]
    pt = {arm: {p: res["prompts"][p][0]["prompt_tokens"] for p in prompts if res["prompts"].get(p)}
          for arm, res in results.items()}
    lines.append(f"\nPrompt tokens as counted by each server (template-mismatch check): {json.dumps(pt)}")
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__.split("\n")[0])
    sub = ap.add_subparsers(dest="cmd", required=True)
    sub.add_parser("list")
    r = sub.add_parser("run")
    r.add_argument("arms", nargs="+", help="arm names, or 'all'")
    r.add_argument("--reps", type=int, default=3)
    r.add_argument("--prompts", default=",".join(PROMPTS), help="comma-separated subset")
    r.add_argument("--out", type=Path, help="JSON results file (merged into if it exists)")
    a = ap.parse_args()

    if a.cmd == "list":
        for arm in ARMS.values():
            print(f"{arm.name:20s} {arm.desc}")
        return 0

    names = list(ARMS) if a.arms == ["all"] else a.arms
    unknown = [n for n in names if n not in ARMS]
    if unknown:
        sys.exit(f"unknown arm(s): {unknown}; see `list`")
    prompts = a.prompts.split(",")
    out = a.out or Path(f"bench-{date.today()}.json")
    data: dict = json.loads(out.read_text()) if out.exists() else {"results": {}}
    data |= {"host": HOST, "ctx": CTX, "reps": a.reps}
    for n in names:
        new = run_arm(ARMS[n], a.reps, prompts)
        # Merge per prompt so a later run of one more prompt keeps the earlier ones.
        old = data["results"].setdefault(n, {"desc": new["desc"], "prompts": {}})
        old["prompts"].update(new["prompts"])
        out.parent.mkdir(parents=True, exist_ok=True)
        out.write_text(json.dumps(data, indent=1))  # after each arm: a crash keeps earlier arms
    print(table(data["results"], prompts))
    return 0


if __name__ == "__main__":
    sys.exit(main())
