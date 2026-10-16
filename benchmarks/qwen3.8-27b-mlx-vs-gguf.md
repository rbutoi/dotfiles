# Qwen3.8-27B on the Mac Studio: LM Studio (MLX) vs llama.cpp (GGUF), with speculative decoding

Measured 2026-10-16 on an M1 Ultra, 64 GB, macOS 27.0.1. Raw numbers:
[`qwen3.8-27b-2026-10-16.json`](qwen3.8-27b-2026-10-16.json). Harness:
[`bench_llm.py`](bench_llm.py) (its docstring explains the method and why).

## Answers

**Can LM Studio do speculative decoding with the MLX build? No, not for this model today.**

- Every Qwen3.8 checkpoint has a `vision_config`, so LM Studio's MLX engine (mlx-llm 1.13.1)
  loads it as a `BatchedVisionModelKit`, and that class's `load_draft_model` raises
  *"Speculative decoding is not currently supported for batched vision models"*.
  The same limitation is reported upstream in
  [lmstudio-ai/mlx-engine#269](https://github.com/lmstudio-ai/mlx-engine/issues/269).
- `lms load qwen/qwen3.8-27b --speculative-draft-mtp` is **accepted but does nothing** on an
  MLX model: speed was identical to the same load without the flag (18.6 vs 18.5 tok/s), and the
  engine has no MTP code path (its bundled `qwen3_5.py` even discards `mtp.*` weights; none of
  the three MLX checkpoints on disk contain any).
- The memory estimate from `lms load --estimate-only` is the same with and without the flag, so it
  tells you nothing about whether the flag takes effect.

**Where speculation does work:**

- **llama.cpp (GGUF)** already has it configured: the Llama app's preset for
  `ggml-org/Qwen3.8-27B-GGUF:Q8_0` passes an MTP draft (`--spec-type draft-mtp`,
  `--spec-draft-n-max 3`). A DFlash draft (`dflash-Qwen3.8-27B-Q8_0.gguf`) is also in the
  Hugging Face cache but not wired into any preset.
- **MLX outside LM Studio**: mlx-vlm drives MTP from a separate ~450 MB drafter,
  [`mlx-community/Qwen3.8-27B-MTP-8bit`](https://huggingface.co/mlx-community/Qwen3.8-27B-MTP-8bit),
  paired with the 8-bit target already in LM Studio's models folder. See
  [`mlx_vlm_serve.py`](mlx_vlm_serve.py).
- Untested: LM Studio's *llama.cpp* engine with a GGUF has its own `--speculative-draft-mtp`
  load flag; that is probably what the flag is for. It was not benchmarked here.

## Results

Decode speed, tokens/second, median of 3 repetitions, temperature 0, thinking off, 32k context
on every arm. Higher is better.

| arm | code | prose | edit | k8s-rbac | long prompt |
|---|---|---|---|---|---|
| LM Studio, MLX 8-bit | 18.5 | 18.4 | 18.1 | 18.3 | 18.1 |
| LM Studio, MLX MXFP8 ¹ | 15.4 | 15.4 | 15.3 | 15.3 | 15.1 |
| LM Studio, MLX 8-bit + `--speculative-draft-mtp` (no-op) | 18.6 | 18.6 | 18.4 | 18.3 | 18.0 |
| mlx-vlm, MLX 8-bit | 18.6 | 18.5 | 18.4 | 18.1 | 18.1 |
| **mlx-vlm, MLX 8-bit + MTP drafter** | 29.4 | 22.2 | 28.3 | 22.8 | 21.2 |
| llama.cpp, Q8_0 | 19.2 | 19.3 | 19.3 | 19.1 | 18.7 |
| **llama.cpp, Q8_0 + MTP** (n-max 3) | 35.8 | 25.2 | 41.3 | 29.6 | 28.0 |
| **llama.cpp, Q8_0 + DFlash** (n-max 7) | 57.9 | 26.4 | 77.2 | 32.2 | 28.4 |
| llama.cpp app router `:9931`, as configured ² | 36.6 | 26.2 | 57.1 | 32.0 | 22.2 |

Speedup over each stack's own non-speculative run: llama.cpp MTP 1.9× / 1.3× / 2.1× / 1.5× /
1.5×; llama.cpp DFlash 3.0× / 1.4× / 4.0× / 1.7× / 1.5×; mlx-vlm MTP 1.6× / 1.2× / 1.5× / 1.3× /
1.2× (same column order).

Time to first token, seconds (median). Short prompts are 40–70 tokens, `edit` is ~410, the long
prompt is ~6.9k tokens of real Python.

| arm | code | prose | edit | k8s-rbac | long prompt |
|---|---|---|---|---|---|
| LM Studio, MLX 8-bit | 2.35 | 2.25 | 4.64 | 1.31 | 43.7 |
| mlx-vlm, MLX 8-bit | 1.28 | 1.19 | 3.36 | 1.43 | 42.2 |
| llama.cpp, Q8_0 | 0.81 | 0.78 | 2.41 | 1.07 | 39.2 |

Draft acceptance (share of drafted tokens the target kept), llama.cpp only:

| arm | code | prose | edit | k8s-rbac | long prompt |
|---|---|---|---|---|---|
| MTP | 84% | 51% | 99% | 60% | 55% |
| DFlash | 70% | 24% | 99% | 33% | 31% |

### Reading the numbers

- **Without speculation the two stacks are close.** llama.cpp Q8_0 is ~4% faster at decode than
  MLX 8-bit (19.2 vs 18.5), both are bandwidth-bound on this machine. The real gap is
  speculation: only llama.cpp can use it inside the apps you already run.
- **Speculation gain depends on the text, not just the model.** It is largest when output copies
  the prompt (`edit`: 99% acceptance, up to 4× with DFlash) or is rigidly structured (`code`),
  and smallest for free prose (`prose`, 24–51% acceptance, 1.2–1.4×). MTP is steadier than
  DFlash: DFlash wins big where acceptance is high and barely beats MTP where it is low.
- **LM Studio adds ~1 s to short-prompt TTFT** compared with the same MLX weights under plain
  mlx-vlm (2.3 vs 1.2 s), and has the same decode speed. Long-prompt prefill is ~160–175 tok/s
  on every stack, so a 7k-token prompt costs 40+ s before the first token.
- **MLX MXFP8 is ~17% slower than MLX affine 8-bit** at decode, despite being the smaller file.

### Caveats

1. **MXFP8 ran with thinking on.** Its chat template ignored `reasoning_effort: none`: the prompt
   was 111 tokens against ~71 elsewhere, and the visible text was empty because the tokens went
   to reasoning. Per-token speed is still valid, but its workload is not the same as the other
   arms'.
2. **The router row is repetition 1 only.** The app passes `--spec-default`, which adds a
   cross-request n-gram cache on top of MTP. Repeated identical greedy prompts then replay
   earlier output: repetitions 2 and 3 of `code` ran at ~120 tok/s with 100% acceptance, which
   measures the cache, not the model. The same flag is why `edit` is faster on the router
   (57.1) than on a plain MTP instance (41.3), a real in-request effect.
3. **Acceptance is not reported for mlx-vlm.** The shim computed it by differencing the drafter's
   counters across a request, which produced nonsense (0%, negative); the drafter seems to reset
   them per generation. Speed numbers for that arm are unaffected.
4. **Small differences in prompt-token counts between servers** (e.g. 42 vs 44 for `code`) come
   from slightly different thinking-off template scaffolding; they do not change the workload
   meaningfully.
5. One outlier (llama.cpp MTP, `prose` rep 3: 11.3 tok/s against 25–26) is why medians are used.
6. The original completions were not kept: the harness stored only the first 160 characters per
   request in this run. It now stores full text for future runs.
7. mlx-vlm was 0.7.8 via `uv`; LM Studio bundles 0.7.3. llama.cpp was build b11429.

## What I'd do

For Qwen3.8-27B on this machine, use llama.cpp with DFlash or MTP: it is the only route to
speculation here and is 1.3–4× faster depending on the text. DFlash is not in any Llama app preset
yet; adding `spec-type = draft-dflash`, `spec-draft-model = …/dflash-Qwen3.8-27B-Q8_0.gguf` and
`spec-draft-n-max = 7` to `~/.config/llama/models.user.ini` would enable it. Revisit LM Studio MLX
if a later engine release supports drafters for vision models.

## Reproducing

```sh
benchmarks/bench_llm.py list
benchmarks/bench_llm.py run llama-q8 llama-q8-mtp --reps 3 --out benchmarks/new.json
```

Arms run one at a time (64 GB holds one 27B model). Needs `uv` locally and on the Mac Studio, and
the drafter downloaded to the Mac Studio's Hugging Face cache.
