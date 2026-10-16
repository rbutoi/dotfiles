"""Minimal OpenAI-style streaming server over mlx-vlm, with optional MTP speculation.

Runs on the Mac Studio under LM Studio's own bundled interpreter, so it needs no installs:

    ~/.lmstudio/extensions/backends/vendor/_amphibian/app-mlx-generate-mac14-arm64@39/bin/python3 \\
        mlx_vlm_serve.py --model <mlx dir> [--draft <MTP drafter dir>] --port 9941

Why this exists: LM Studio's MLX engine cannot speculate on Qwen3.8. Its
`BatchedVisionModelKit.load_draft_model` raises "Speculative decoding is not currently
supported for batched vision models" (every Qwen3.8 checkpoint has a `vision_config`), and
its `lms load --speculative-draft-mtp` is accepted for MLX models but never wired up. The
mlx-vlm it bundles *does* implement MTP drafting (`mlx_vlm/speculative/`), so this file
is the shortest path to "the same MLX stack, with speculation" for a fair comparison.

It is a benchmarking shim, not a general server: one request at a time, text only, no
tools, and just the fields `bench_llm.py` reads. `mlx_vlm.server` itself is unusable here
because LM Studio's trimmed environment lacks `uvicorn` and `mlx_audio`.

The final SSE event carries `usage` and a llama.cpp-shaped `timings` object so the benchmark
client treats it like any other arm. Known bug: `draft_n` / `draft_n_accepted` are computed by
differencing the drafter's `draft_lens` / `accept_lens` before and after a request, and the
results were nonsense (0%, negative), apparently because the drafter resets those lists per
generation. Trust the speed figures from this server, not its acceptance rate.
"""

import argparse
import json
import threading
import time
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer

from mlx_vlm import load  # ty: ignore[unresolved-import]
from mlx_vlm.generate.dispatch import stream_generate  # ty: ignore[unresolved-import]
from mlx_vlm.speculative.drafters import (  # ty: ignore[unresolved-import]
    load_drafter,
    validate_drafter_compatibility,
)

ap = argparse.ArgumentParser()
ap.add_argument("--model", required=True)
ap.add_argument("--draft", help="MTP drafter checkpoint; omit for plain autoregressive")
ap.add_argument("--draft-block-size", type=int, help="draft tokens per round (drafter default if unset)")
ap.add_argument("--port", type=int, default=9941)
args = ap.parse_args()

model, processor = load(args.model)
draft, draft_kind = None, None
if args.draft:
    draft, draft_kind = load_drafter(args.draft)
    validate_drafter_compatibility(model, draft, draft_kind)
    print(f"drafter {args.draft} kind={draft_kind}", flush=True)

lock = threading.Lock()  # one generation at a time: the GPU is the shared resource anyway
tokenizer = getattr(processor, "tokenizer", processor)


def spec_counts() -> tuple[int, int]:
    """(drafted, accepted) totals so far; the drafter appends one entry per round."""
    if draft is None:
        return 0, 0
    return sum(getattr(draft, "draft_lens", None) or []), sum(getattr(draft, "accept_lens", None) or [])


class Handler(BaseHTTPRequestHandler):
    def log_message(self, format, *args):
        pass

    def do_GET(self):
        self.send_response(200 if self.path == "/health" else 404)
        self.end_headers()
        self.wfile.write(b"ok")

    def do_POST(self):
        body = json.loads(self.rfile.read(int(self.headers["content-length"])))
        thinking = (body.get("chat_template_kwargs") or {}).get("enable_thinking", True)
        prompt = tokenizer.apply_chat_template(
            body["messages"], tokenize=False, add_generation_prompt=True, enable_thinking=thinking
        )
        kwargs = {"max_tokens": body.get("max_tokens", 256), "temperature": body.get("temperature", 0.0)}
        if draft is not None:
            kwargs |= {"draft_model": draft, "draft_kind": draft_kind}
            if args.draft_block_size:
                kwargs["draft_block_size"] = args.draft_block_size

        self.send_response(200)
        self.send_header("content-type", "text/event-stream")
        self.end_headers()

        def send(obj):
            self.wfile.write(b"data: " + json.dumps(obj).encode() + b"\n\n")
            self.wfile.flush()

        with lock:
            d0, a0 = spec_counts()
            last = None
            t0 = time.perf_counter()
            for chunk in stream_generate(model, processor, prompt, **kwargs):
                last = chunk
                if chunk.text:
                    send({"choices": [{"delta": {"content": chunk.text}}]})
            d1, a1 = spec_counts()
        assert last is not None, "stream_generate produced no chunks"
        timings = {"prompt_per_second": last.prompt_tps, "predicted_per_second": last.generation_tps}
        if draft is not None:
            timings |= {"draft_n": d1 - d0, "draft_n_accepted": a1 - a0}
        send({"choices": [], "timings": timings, "usage": {
            "prompt_tokens": last.prompt_tokens, "completion_tokens": last.generation_tokens,
            "wall_s": time.perf_counter() - t0}})
        self.wfile.write(b"data: [DONE]\n\n")


ThreadingHTTPServer(("0.0.0.0", args.port), Handler).serve_forever()
