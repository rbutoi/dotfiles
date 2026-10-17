# Which local models can drive opencode, and how fast

Partial: the LM Studio sweep has finished 15 of 17 models. Measured 2026-10-16 on a 48 GB MacBook and a 64 GB M1 Ultra Mac Studio. Raw numbers:
[`opencode-agent-bench.json`](opencode-agent-bench.json). Harness:
[`opencode_agent_bench.py`](opencode_agent_bench.py) (its docstring explains the method and why).

## Answer so far

**19 of 28 models finished all four tasks correctly.** Passing is easy; speed separates them.

- The same four tasks take between 1m, 21s and 1m, 42s on gpt-oss-20b and Qwen3.6-35B-A3B, and 16m, 58s on the dense Gemma 4 31B.
- On the two models the 48 GB laptop can hold, it is about as fast as the Studio, so the Studio is for models that do not fit, not for speed.
- Failures are tool-call problems, not reasoning problems. Gemma 4 26B-A4B invents a tool called `execute` and writes the call as plain text in a format of its own. Laguna XS 2.1 returns nothing on two tasks. LFM2.5 gets the files right and then never stops, so its timeouts count as failures. LFM2-24B narrates ("Would you like me to proceed?") and invents tool names instead of acting.
- The same weights can behave differently under a different engine: gpt-oss-20b passes 4/4 on llama.cpp and 2/4 on LM Studio, where one run leaked its raw tool call as text.

## Method

Four tiny fixture projects, each run through the real `opencode run` in a fresh temp directory:

| task | needs |
|---|---|
| bugfix | read one file, make one edit so a test passes |
| spec | read a spec and a test, write a new module, run the test |
| rename | rename a function across five files and a README, then run the tests |
| debug | a test fails because of a bug in a different file than the one it names |

The harness judges the files the model left behind by running tests **it owns**: it writes its own copy of each test back over the
model's before checking, so deleting or weakening a test cannot score a pass. A run that hits the 10m timeout is a failure even if its
files were right, because an agent that never stops leaves the user waiting. One attempt per model and task at the server's default
sampling, so this is a smoke ranking and a one-task difference is noise. LM Studio models are loaded explicitly at 65,536 tokens; llama.cpp
models run at the context the Llama app pins in `~/.config/llama/models.user.ini`.

## Results

### MacBook, llama.cpp (models on the internal disk)

| model | bugfix | spec | rename | debug | passed | total | load |
|---|---|---|---|---|---|---|---|
| gpt-oss-20b | ✓ 17s | ✓ 23s | ✓ 27s | ✓ 14s | 4/4 | 1m, 21s | 0s |
| qwen3.6-35b-a3b | ✓ 19s | ✓ 14s | ✓ 35s | ✓ 22s | 4/4 | 1m, 30s | 8s |

### Mac Studio, llama.cpp (models on the internal disk)

| model | bugfix | spec | rename | debug | passed | total | load |
|---|---|---|---|---|---|---|---|
| qwen3.6-35b-a3b | ✓ 23s | ✓ 25s | ✓ 36s | ✓ 16s | 4/4 | 1m, 41s | 13s |
| gpt-oss-20b | ✓ 17s | ✓ 24s | ✓ 44s | ✓ 17s | 4/4 | 1m, 42s | 1s |
| nemotron-3.5-30b-a3b | ✓ 33s | ✓ 52s | ✓ 1m, 15s | ✓ 1m, 9s | 4/4 | 3m, 49s | 24s |
| glm-4.7-flash | ✓ 45s | ✓ 1m, 42s | ✓ 1m, 51s | ✓ 37s | 4/4 | 4m, 55s | 18s |
| qwen3.8-27b | ✓ 1m, 8s | ✓ 1m, 8s | ✓ 1m, 25s | ✓ 1m, 16s | 4/4 | 4m, 56s | 23s |
| devstral-small-2 | ✓ 1m, 24s | ✓ 1m, 23s | ✓ 1m, 47s | ✓ 1m, 11s | 4/4 | 5m, 45s | 25s |
| qwen3.6-27b | ✓ 1m, 41s | ✓ 1m, 10s | ✓ 2m, 4s | ✓ 1m, 12s | 4/4 | 6m, 8s | 19s |
| gemma-4-31b | ✓ 2m, 40s | ✓ 3m, 54s | ✓ 5m, 33s | ✓ 4m, 52s | 4/4 | 16m, 58s | 23s |
| laguna-xs-2.1 | ✓ 22s | ✓ 23s | ✗ 9s | ✗ 9s | 2/4 | 1m, 3s | 24s |
| gemma-4-26b-a4b | ✓ 34s | ✗ 10m timeout | ✓ 1m, 28s | ✗ 21s | 2/4 | 12m, 22s | 18s |
| lfm2.5-24b-a2b | ✓ 2m, 29s | ✗ 10m timeout | ✗ 10m timeout | ✗ 10m timeout | 1/4 | 32m, 29s | 12s |

### Mac Studio, LM Studio (models on the external SSD)

| model | bugfix | spec | rename | debug | passed | total | load |
|---|---|---|---|---|---|---|---|
| nvidia-nemotron-3-nano-30b-a3b-mlx | ✓ 40s | ✓ 1m, 24s | ✓ 53s | ✓ 30s | 4/4 | 3m, 28s | 43s |
| zai-org/glm-4.7-flash | ✓ 40s | ✓ 58s | ✓ 1m, 41s | ✓ 59s | 4/4 | 4m, 18s | 42s |
| google/gemma-4-26b-a4b-qat | ✓ 30s | ✓ 1m, 27s | ✓ 1m, 34s | ✓ 56s | 4/4 | 4m, 27s | 26s |
| mistralai/devstral-small-2-2512 | ✓ 1m, 22s | ✓ 1m, 35s | ✓ 1m, 33s | ✓ 54s | 4/4 | 5m, 23s | 56s |
| qwen/qwen3.8-27b | ✓ 1m, 56s | ✓ 2m, 32s | ✓ 2m, 42s | ✓ 1m, 39s | 4/4 | 8m, 49s | 40s |
| prism-ml/bonsai-27b | ✓ 1m, 37s | ✓ 2m, 10s | ✓ 3m, 53s | ✓ 1m, 31s | 4/4 | 9m, 12s | 16s |
| qwen3.8-27b@mxfp8 | ✓ 2m, 2s | ✓ 2m, 49s | ✓ 3m, 50s | ✓ 2m, 26s | 4/4 | 11m, 8s | 39s |
| google/gemma-4-31b-qat | ✓ 3m, 51s | ✓ 4m, 14s | ✓ 3m, 16s | ✓ 3m, 45s | 4/4 | 15m, 5s | 46s |
| meta/muse-glimmer | ✓ 2m, 17s | ✓ 3m, 52s | ✓ 6m, 46s | ✓ 2m, 49s | 4/4 | 15m, 44s | 40s |
| google/gemma-4-e4b | ✓ 33s | ✓ 1m, 44s | ✓ 54s | ✗ 1m, 19s | 3/4 | 4m, 31s | 18s |
| openai/gpt-oss-20b | ✓ 18s | ✓ 26s | ✗ 20s | ✗ 9s | 2/4 | 1m, 14s | 30s |
| google/gemma-4-e2b | ✓ 56s | ✓ 2m, 2s | ✗ 1m, 14s | ✗ 1m, 19s | 2/4 | 5m, 30s | 8s |
| nvidia/nemotron-3-nano-omni | ✓ 39s | ✓ 1m, 21s | ✗ 1m, 42s | ✗ 2m, 41s | 2/4 | 6m, 24s | 1m, 12s |
| lfm2.5-1.2b-instruct-mlx | ✗ 40s | ✗ 4s | ✗ 2s | ✗ 3s | 0/4 | 49s | 5s |
| lfm2-24b-a2b-mlx | ✗ 16s | ✗ 10s | ✗ 15s | ✗ 12s | 0/4 | 54s | 32s |
| google/gemma-4-31b | did not load |  |  |  | 0/0 | | | <!-- the model folder on the Studio was an incomplete download (1 of 4 weight shards missing) -->
| qwen3-coder-next-mlx | did not load |  |  |  | 0/0 | | | <!-- the model folder on the Studio was an incomplete download (2 of 9 weight shards missing) -->

- `google/gemma-4-31b` did not load: the model folder on the Studio was an incomplete download (1 of 4 weight shards missing).
- `qwen3-coder-next-mlx` did not load: the model folder on the Studio was an incomplete download (2 of 9 weight shards missing).

## Same model, two engines

| model | llama.cpp | LM Studio | faster | reading |
|---|---|---|---|---|
| Qwen3.8-27B | 4/4, 4m, 56s (GGUF Q8, MTP draft) | 4/4, 8m, 49s (MLX 8-bit) | llama.cpp 1.8× | llama.cpp is faster because it can speculate with an MTP draft and LM Studio cannot for this model. |
| GLM-4.7-Flash | 4/4, 4m, 55s (GGUF Q8) | 4/4, 4m, 18s (MLX 8-bit) | about equal | Neither side has a draft model, and the times are close. |
| Devstral Small 2 | 4/4, 5m, 45s (GGUF Q8) | 4/4, 5m, 23s (GGUF Q8) | about equal | The same file on both engines: a tie. |
| gpt-oss-20b | 4/4, 1m, 42s (GGUF MXFP4) | 2/4, 1m, 14s (MLX MXFP4) | not comparable: different results | Same weights, different result: one LM Studio run printed its raw tool call as text, another stopped before running the tests. |
| Gemma 4 31B | 4/4, 16m, 58s (GGUF Q8, DFlash draft) | 4/4, 15m, 5s (GGUF Q4_0 (QAT)) | about equal | Different quantisations, so only roughly comparable; both take a quarter of an hour. |

## Where the models live

Storage speed changes how long a model takes to load, not how fast it runs once loaded.

| storage | read | 30 GB model |
|---|---|---|
| MacBook internal disk | 6,900 MB/s | 4s |
| Studio internal disk | 4,000 MB/s | 8s |
| External SSD, 10 Gb/s cable | 650 MB/s | 46s |
| Passport hard disk, USB 3 | 104 MB/s | 4m, 48s |
| External SSD on a USB 2 cable | 33 MB/s | 15m, 9s |

These are uncached reads of several gigabytes. The harness also records a 1 GiB read per run in `storage`, which can be served partly
from memory when the file was read recently, so those per-run figures run high (1,670 MB/s against 620 to 690 measured for the SSD).
The SSD's writes run at about 770 MB/s for the first 3 GiB and then about 125 MB/s once its fast cache fills.
The Studio's internal disk was 95% full; moving LM Studio's 419 GiB of models to the SSD took it to 48%.

## What went wrong along the way

- The size guard read every model as 0 GB: `stat` did not follow the Hugging Face cache's symlinks. Fixed with `stat -L`.
- A model too big for the laptop froze it (Qwen3.8-27B at Q8 with a 64k context on 48 GB). The harness now refuses oversized models and a
  watchdog kills the model server on low memory.
- LM Studio runs failed instantly with `provider.no-route`: a fresh opencode process answers before it has discovered LM Studio's models.
  Listing the models in the config fixed most of it and the harness retries the rest. Four failed records were removed, not counted.
- Timeouts were scored as passes until the harness was fixed (`f263728`); LFM2.5 was briefly reported as 4/4.
- The external SSD first ran at 33 MB/s because of a USB 2 cable, and LM Studio hung behind a macOS "allow access to a removable volume"
  dialog that nobody could click over ssh.

## Conclusion

In progress. The conclusion and a reflection on the exercise go here when the sweep completes.

## Reproducing

```sh
benchmarks/opencode_agent_bench.py --models gpt-oss-20b qwen3.6-35b-a3b                    # this machine
benchmarks/opencode_agent_bench.py --provider mac-studio-llama --models qwen3.8-27b        # Studio, llama.cpp
benchmarks/opencode_agent_bench.py --provider lmstudio --models qwen/qwen3.8-27b           # Studio, LM Studio
benchmarks/opencode_agent_bench.py --provider lmstudio --storage-only --models qwen/qwen3.8-27b   # just the storage speed
```

`touch ~/.cache/opencode-agent-bench.pause` pauses a sweep between models with nothing loaded (remove the file to continue).
