#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""
opencode agent bench report
===========================
Turns `opencode-agent-bench.json` (what `opencode_agent_bench.py` records) into the two things a
person reads: the write-up `opencode-agent-bench.md`, and an optional single-file HTML page
(charts, tooltips, light and dark themes) built from `opencode_agent_bench_report.html`.

Everything numeric is computed from the results file, so a table cannot drift from the data. The
prose (findings, method, lessons, conclusion) is data at the top of this file, shared by both
outputs, so the two cannot disagree either; edit it there and rerun.

Scoring: a task passed only if `ok and not timed_out`. Since the timeout fix the harness records
that itself, but the rule is applied here too so an older record cannot score as a pass.

Models left out of a report:
  - EXCLUDED: decision models, not chat models, so they have no place in a list of models to run
    an agent with.
  - A model that did not load is shown as such, with the reason in LOAD_NOTES when it is known.

The decode-speed section comes from a separate earlier study (`qwen3.8-27b-2026-10-16.json`) and
is only built when that file is there.

Usage
-----
    opencode_agent_bench_report.py                       # rewrite opencode-agent-bench.md
    opencode_agent_bench_report.py --html /tmp/page.html # also write the HTML page
"""

import argparse
import html
import json
import statistics
import time
from collections import defaultdict
from pathlib import Path

HERE = Path(__file__).parent
RESULTS = HERE / "opencode-agent-bench.json"
STUDY = HERE / "qwen3.8-27b-2026-10-16.json"
TEMPLATE = HERE / "opencode_agent_bench_report.html"
TASKS = ["bugfix", "spec", "rename", "debug"]
LM_PLANNED = 17  # LM Studio models in the sweep

# provider -> (machine, engine, series slot in the HTML palette, blurb)
GROUPS = {
    "llama-cpp": ("MacBook", "llama.cpp", 1, "48 GB laptop, models on the internal disk"),
    "mac-studio-llama": ("Mac Studio", "llama.cpp", 2, "64 GB, models on the internal disk"),
    "lmstudio": ("Mac Studio", "LM Studio (MLX)", 3, "64 GB, models on the external SSD"),
}
EXCLUDED = {"d3-mini-mlx", "d3-flash-mlx"}  # decision models, not chat models
LOAD_NOTES = {  # why a model did not load, when it is known
    "google/gemma-4-31b": "the model folder on the Studio was an incomplete download (1 of 4 weight shards missing)",
    "qwen3-coder-next-mlx": "the model folder on the Studio was an incomplete download (2 of 9 weight shards missing)",
}
# model, llama.cpp (provider, key, format), LM Studio (key, format), what to read from it
PAIRS = [
    ("Qwen3.8-27B", ("mac-studio-llama", "qwen3.8-27b", "GGUF Q8, MTP draft"), ("qwen/qwen3.8-27b", "MLX 8-bit"),
     "llama.cpp is faster because it can speculate with an MTP draft and LM Studio cannot for this model."),
    ("GLM-4.7-Flash", ("mac-studio-llama", "glm-4.7-flash", "GGUF Q8"), ("zai-org/glm-4.7-flash", "MLX 8-bit"),
     "Neither side has a draft model, and the times are close."),
    ("Devstral Small 2", ("mac-studio-llama", "devstral-small-2", "GGUF Q8"), ("mistralai/devstral-small-2-2512", "GGUF Q8"),
     "The same file on both engines: a tie."),
    ("gpt-oss-20b", ("mac-studio-llama", "gpt-oss-20b", "GGUF MXFP4"), ("openai/gpt-oss-20b", "MLX MXFP4"),
     "Same weights, different result: one LM Studio run printed its raw tool call as text, another stopped before running the tests."),
    ("Gemma 4 31B", ("mac-studio-llama", "gemma-4-31b", "GGUF Q8, DFlash draft"), ("google/gemma-4-31b-qat", "GGUF Q4_0 (QAT)"),
     "Different quantisations, so only roughly comparable; both take a quarter of an hour."),
    ("Gemma 4 26B-A4B", ("mac-studio-llama", "gemma-4-26b-a4b", "GGUF Q8, DFlash draft"), ("google/gemma-4-26b-a4b-qat", "MLX 4-bit (QAT)"),
     "The engine and the quantisation both differ, so this does not say which mattered. The Q8 build on llama.cpp wrote one tool call as text and looped on another task; the 4-bit MLX build passed everything."),
]

# ---- prose, shared by both outputs ----------------------------------------------------------------
FINDINGS = [
    ("Passing is easy; speed separates the models.",
     "Twenty of the 30 models that completed pass all four tasks. The same four tasks take 1m, 21s on gpt-oss-20b, 2m, 13s on Qwen3-Coder-Next, and 16m, 58s on the dense Gemma 4 31B."),
    ("The laptop keeps up on the two models it can hold.",
     "gpt-oss-20b and Qwen3.6-35B-A3B finish in about the same time on the MacBook as on the Studio, "
     "so the Studio is for models that do not fit in 48 GB, not for speed."),
    ("Failures are tool-call problems, not reasoning problems.",
     "Gemma 4 26B-A4B invents a tool called execute and writes the call as plain text in a format of its own, not the one its chat template defines. "
     "Laguna XS 2.1 returns nothing on two tasks. LFM2.5 gets the files right and then never stops, so its three timeouts count as failures. "
     "LFM2-24B narrates (\"Would you like me to proceed?\") and invents tool names instead of acting."),
    ("The same weights can behave differently under a different engine.",
     "gpt-oss-20b passes 4/4 on llama.cpp and 2/4 on LM Studio, where one run printed its raw tool call as text."),
]
CONCLUSION: list[str] | None = [  # paragraphs; None shows "in progress"
    "What to run. On the MacBook, Qwen3.6-35B-A3B (Q4) or gpt-oss-20b: each passes all four tasks in about a minute and a half and fits beside the apps "
    "in 48 GB. I would pick Qwen3.6-35B-A3B as the default, since it is the larger model at the same speed, but these four tasks cannot say that it is better. "
    "On the Studio, Qwen3.6-35B-A3B on llama.cpp (1m, 41s) and Qwen3-Coder-Next in LM Studio (2m, 13s) are the fastest with clean sheets, and Qwen3-Coder-Next is by far "
    "the fastest of the large models; Nemotron 3.5 Lightning (3m, 49s) is next. The dense 24 to 31B models pass too, but take 5 to 17 minutes for the same result.",
    "The engine matters less than the model, with two exceptions. llama.cpp is faster where it can use a draft model for speculative decoding (Qwen3.8-27B: 1.8×), "
    "and is even with LM Studio where it cannot (GLM-4.7-Flash, Devstral Small 2). LM Studio was the less reliable at turning a model's tool call into a tool call: "
    "gpt-oss-20b passes everything on llama.cpp and two of four on LM Studio. Choose per model, not per engine.",
    "Failures are about acting, not about size. The models that failed invented tools, wrote tool calls as plain text, narrated instead of doing, or never stopped, "
    "and they range from 1.2B to 30B parameters. A 4-bit MLX build of Gemma 4 26B-A4B passed everything while its 8-bit GGUF on llama.cpp did not, so a failure here "
    "belongs to a model, engine and quantisation together.",
    "Storage cost load time, not run time. A 28 GB model loads from the external SSD in one to two minutes against 20 to 25 seconds from the internal disk, so the SSD is the place "
    "for models that are not in daily use, and moving 485 GiB there took the Studio's internal disk from 95% to 40% full.",
    "Reflection. Almost every wrong number in this exercise looked right until I checked it against something independent of the thing being measured: a size guard that "
    "read every model as 0 GB, a per-run disk speed about 2.7 times too high, timeouts scored as passes, two models blamed on LM Studio that were incomplete downloads (found by hashing "
    "the files against Hugging Face's own checksums), and a cause I stated before testing it. The most expensive mistake was loading a model onto the laptop before working "
    "out whether it would fit, which froze the machine; the arithmetic I did afterwards took minutes. What I would do differently is the order: check what can go wrong before the "
    "first load, and treat a surprising result as a measurement problem until something independent agrees.",
    "What this does not show. One attempt per model and task, four small tasks, and the same model compared across engines in different quantisations, so a one-task difference "
    "is noise and the ranking is a first filter, not a verdict. The next step that would change the picture most is harder, longer tasks drawn from a real repository, "
    "repeated several times, with the thinking effort pinned to the same setting on every engine.",
]

TASK_ABOUT = [
    ("bugfix", "read one file and make one edit so a test passes"),
    ("spec", "read a spec and a test, write a new module, run the test"),
    ("rename", "rename a function across five files and a README, then run the tests"),
    ("debug", "a test fails because of a bug in a different file than the one it names; find it and fix it properly"),
]
METHOD = (
    "Each task runs through the real `opencode run` in a fresh temp directory. The harness judges the files the model left behind by running "
    "tests it owns: it writes its own copy of each test back over the model's before checking, so deleting or weakening a test cannot score a pass. "
    "A run that hits the 10m timeout is a failure even if its files were right, because an agent that never stops leaves the user waiting. "
    "One attempt per model and task at the server's default sampling, so this is a smoke ranking and a one-task difference is noise. "
    "LM Studio models are loaded explicitly at 65,536 tokens; llama.cpp models run at the context the Llama app pins in `~/.config/llama/models.user.ini`."
)
STORAGE = [  # label, read MB/s, note
    ("MacBook internal disk", 6900, "measured by the harness"),
    ("Studio internal disk", 4000, "measured by the harness (3,600 to 4,100)"),
    ("External SSD, 10 Gb/s cable", 650, "measured 620 to 690 uncached; writes 770 for the first 3 GiB, then about 125 once its fast cache fills"),
    ("Passport hard disk, USB 3", 104, "write speed; a spinning disk"),
    ("External SSD, USB 2 cable", 33, "the same drive on the wrong cable: a 480 Mb/s link"),
]
STORAGE_NOTE = (
    "Storage speed changes how long a model takes to load, not how fast it runs once loaded. The last column is the time to read a 30 GB model at that speed. "
    "These are uncached reads of several gigabytes. The harness also records a 1 GiB read per run, which can be served partly from memory when the file was read "
    "recently, so those per-run figures run high (1,670 MB/s against 620 to 690 measured for the SSD) and are not shown. "
    "The Studio's internal disk was 95% full; moving LM Studio's 419 GiB of models to the SSD took it to 48%."
)
LESSONS = [
    ("The size guard read every model as 0 GB.", "`stat` did not follow the Hugging Face cache's symlinks, so it measured the links. Fixed with `-L` and checked against known sizes."),
    ("LM Studio runs failed instantly with `no-route`.", "A fresh opencode process answers before it has discovered LM Studio's models (8 of 8 runs lost the race). Listing the models in the config fixed most of it, and the harness retries the rest. Four failed records were removed, not counted."),
    ("Timeouts were scored as passes.", "The harness documented a timeout as a failure but checked the files after killing the run, so LFM2.5's three runs, which had the right files but never stopped, counted as passes. They are failures now, and new records keep whether the files were right in a separate field."),
    ("A model too big for the laptop froze it.", "Qwen3.8-27B at Q8 with a 64k context starved a 48 GB machine. The harness now refuses oversized models and a watchdog kills the model server on low memory."),
    ("The external SSD ran at 33 MB/s.", "It negotiated USB 2.0 over a data-poor cable. A 10 Gb/s cable gave about 650 MB/s."),
    ("LM Studio hung behind a macOS prompt.", "The first launch against an external volume shows an allow-access dialog on the Studio's own screen. Over ssh nobody can click it."),
    ("Two LM Studio models would not load, for different reasons.", "Both folders on the Studio were incomplete downloads, with weight shards missing before anything was moved; fetching the shards fixed Gemma 4 31B. Qwen3-Coder-Next (44.9 GB on a 64 GB machine) was then refused by LM Studio's own strictest loading guardrail; with it off, the model loaded in 64s with 45% of memory free."),
    ("Two statements of mine were wrong.", "I blamed Gemma's failures on tool-call tokens typed `user_defined` in the GGUF (llama.cpp overrides that at load, and the model had invented a tool), and I reported LFM2.5 as passing all four tasks until the table showed its timeouts. Each was corrected against the data."),
]
REPRODUCING = """\
benchmarks/opencode_agent_bench.py --models gpt-oss-20b qwen3.6-35b-a3b                    # this machine
benchmarks/opencode_agent_bench.py --provider mac-studio-llama --models qwen3.8-27b        # Studio, llama.cpp
benchmarks/opencode_agent_bench.py --provider lmstudio --models qwen/qwen3.8-27b           # Studio, LM Studio
benchmarks/opencode_agent_bench.py --provider lmstudio --storage-only --models qwen/qwen3.8-27b   # just the storage speed
benchmarks/opencode_agent_bench_report.py --html /tmp/page.html                            # regenerate this write-up (and a page)"""

# The decode-speed study: arm key, label, HTML series slot, the arm its speedup is measured against.
ARMS = [
    ("llama-q8-dflash", "llama.cpp · Q8_0 + DFlash", 2, "llama-q8"),
    ("llama-q8-mtp", "llama.cpp · Q8_0 + MTP", 2, "llama-q8"),
    ("llama-router", "llama.cpp app · MTP, as configured (one run)", 2, "llama-q8"),
    ("llama-q8", "llama.cpp · Q8_0", 2, "llama-q8"),
    ("mlxvlm-8bit-mtp", "mlx-vlm · MLX 8-bit + MTP", 4, "mlxvlm-8bit"),
    ("mlxvlm-8bit", "mlx-vlm · MLX 8-bit", 4, "mlxvlm-8bit"),
    ("lms-mlx8-mtp-flag", "LM Studio · MLX 8-bit + MTP flag (no effect)", 3, "lms-mlx8"),
    ("lms-mlx8", "LM Studio · MLX 8-bit", 3, "lms-mlx8"),
    ("lms-mxfp8", "LM Studio · MLX MXFP8", 3, "lms-mlx8"),
]
WORKLOADS = [("code", "Code"), ("prose", "Prose"), ("edit", "Edit"), ("k8s-rbac", "Structured"), ("longprompt", "7k-token prompt")]
ENGINE_NOTES = [
    ("Without speculation the engines are close.", "llama.cpp runs Q8_0 at 19.2 tokens per second on code and LM Studio's MLX 8-bit at 18.5, because both are limited by memory bandwidth."),
    ("Speculative decoding is where llama.cpp pulls ahead.", "A DFlash drafter takes code from 19.2 to 57.9 tokens per second (3.0×) and edits to 77.2 (4.0×); MTP gives 1.9× and 2.1×. Free prose gains the least, 1.3 to 1.4×."),
    ("LM Studio cannot use it for this model.", "Qwen3.8 is a vision model, and LM Studio's MLX engine refuses drafters for those. Its MTP flag is accepted and does nothing (18.6 against 18.5)."),
    ("MXFP8 is slower than 8-bit.", "LM Studio's MXFP8 build decodes about 17% slower than the standard MLX 8-bit one."),
    ("Prefill is the same everywhere.", "A 7,000-token prompt takes about 40s to the first token on every stack, roughly 160 to 175 tokens per second, which is the cost of opencode's first turn."),
]


# ---- scoring and data ----------------------------------------------------------------------------------
def fmt_dur(sec: float) -> str:
    """Durations everywhere as minutes and seconds, units attached: 1,949 seconds is 32m, 29s."""
    sec = round(sec)
    if sec < 60:
        return f"{sec}s"
    m, r = divmod(sec, 60)
    return f"{m}m" if r == 0 else f"{m}m, {r}s"


def passed(t: dict) -> bool:
    """Passed only if the check passed and the run finished: a run that hit the timeout is a failure."""
    return bool(t["ok"]) and not t.get("timed_out")


def load_models(rows: list[dict]) -> dict:
    """(provider, model) -> its task records, load time, and load error, with excluded models dropped."""
    models: dict = defaultdict(lambda: {"tasks": {}, "load": None, "error": None})
    for r in rows:
        if r["model"] in EXCLUDED:
            continue
        m = models[(r.get("provider", "llama-cpp"), r["model"])]
        m["key"] = r["model"]
        if "error" in r:
            m["error"] = str(r["error"]).removeprefix("load: ")
            continue
        m["tasks"][r["task"]] = r
        m["load"] = r.get("load_s", m["load"])
        m["volume"] = (r.get("storage") or {}).get("volume", m.get("volume", ""))
    for m in models.values():
        done = list(m["tasks"].values())
        m["n"] = len(done)
        m["passes"] = sum(passed(t) for t in done)
        m["total"] = sum(t["wall_s"] for t in done)
    return models


def load_err(m: dict) -> str:
    return LOAD_NOTES.get(m["key"], m["error"])


def pair_stats(models: dict, prov: str, key: str) -> tuple[int, float] | None:
    m = models.get((prov, key))
    return (m["passes"], m["total"]) if m and m["n"] == len(TASKS) else None


def verdict(a: tuple, b: tuple, kind: str) -> str:
    """A speed verdict only means something when both engines got the same result."""
    if a[0] != b[0]:
        return "not comparable: different results"
    ratio = b[1] / a[1]
    suffix = " faster" if kind == "html" else ""
    if ratio >= 1.15:
        return f"llama.cpp {ratio:.1f}×{suffix}"
    return f"LM Studio {1 / ratio:.1f}×{suffix}" if ratio <= 1 / 1.15 else "about equal"


def sorted_group(models: dict, prov: str) -> list[tuple[str, dict]]:
    items = [(m["key"], m) for (p, _), m in models.items() if p == prov]
    return sorted(items, key=lambda x: (-x[1]["passes"] if x[1]["n"] == len(TASKS) else 1, x[1]["total"] if x[1]["n"] else 1e9))


def summary(models: dict) -> dict:
    complete = [m for m in models.values() if m["n"] == len(TASKS)]
    return {
        "complete": len(complete),
        "perfect": sum(1 for m in complete if m["passes"] == len(TASKS)),
        "runs": sum(m["n"] for m in models.values()),
        "lm_done": sum(1 for (p, _), m in models.items() if p == "lmstudio" and m["n"] == len(TASKS)),
        "no_load": sum(1 for m in models.values() if m["n"] == 0 and m["error"]),
    }


def study_tps() -> dict | None:
    """Median decode tok/s per arm and workload; the app-router arm has one valid run (see the study)."""
    if not STUDY.exists():
        return None
    out = {}
    for arm, a in json.loads(STUDY.read_text())["results"].items():
        reps = {w: [r["decode_tps"] for r in a["prompts"][w]] for w, _ in WORKLOADS}
        out[arm] = {w: (v[0] if arm == "llama-router" else statistics.median(v)) for w, v in reps.items()}
    return out


# ---- markdown -----------------------------------------------------------------------------------------------
def md_cell(t: dict | None) -> str:
    if t is None:
        return "·"
    return f"{'✓' if passed(t) else '✗'} {fmt_dur(t['wall_s'])}" + (" timeout" if t.get("timed_out") else "")


def md_table(models: dict, prov: str) -> str:
    items = sorted_group(models, prov)
    if not items:
        return ""
    out = [f"### {GROUPS[prov][0]}, {GROUPS[prov][1]}: {GROUPS[prov][3]}", "",
           "| model | " + " | ".join(TASKS) + " | passed | total | load |", "|---|" + "---|" * (len(TASKS) + 3)]
    notes = []
    for name, m in items:
        if m["n"] == 0:
            out.append(f"| {name} | did not load |" + " |" * (len(TASKS) - 1) + " 0/0 | | |")
            notes.append(f"- `{name}` did not load: {load_err(m)}.")
            continue
        out.append(f"| {name} | " + " | ".join(md_cell(m["tasks"].get(t)) for t in TASKS)
                   + f" | {m['passes']}/{m['n']} | {fmt_dur(m['total'])} | {fmt_dur(m['load'] or 0)} |")
    return "\n".join(out) + "\n" + ("\n" + "\n".join(notes) + "\n" if notes else "")


def render_md(models: dict) -> str:
    s = summary(models)
    status = f"Partial: the LM Studio sweep has finished {s['lm_done']} of {LM_PLANNED} models." if not CONCLUSION else "Final."
    pairs = ["| model | llama.cpp | LM Studio | faster | reading |", "|---|---|---|---|---|"]
    for name, (pa, ka, fa), (kb, fb), note in PAIRS:
        a, b = pair_stats(models, pa, ka), pair_stats(models, "lmstudio", kb)
        if a and b:
            pairs.append(f"| {name} | {a[0]}/4, {fmt_dur(a[1])} ({fa}) | {b[0]}/4, {fmt_dur(b[1])} ({fb}) | {verdict(a, b, 'md')} | {note} |")
    storage = ["| storage | read | 30 GB model |", "|---|---|---|"] + [
        f"| {label} | {mbs:,} MB/s | {fmt_dur(30000 / mbs)} |" for label, mbs, _ in STORAGE]
    conclusion = "\n\n".join(CONCLUSION) if CONCLUSION else "In progress. The conclusion and a reflection on the exercise go here when the sweep completes."
    return f"""# Which local models can drive opencode, and how fast

{status} Measured 2026-10-16 on a 48 GB MacBook and a 64 GB M1 Ultra Mac Studio. Raw numbers:
[`opencode-agent-bench.json`](opencode-agent-bench.json). Harness:
[`opencode_agent_bench.py`](opencode_agent_bench.py) (its docstring explains the method and why).
Generated by [`opencode_agent_bench_report.py`](opencode_agent_bench_report.py).

## Answer

**{s['perfect']} of {s['complete']} models finished all four tasks correctly.**

""" + "\n".join(f"- **{h}** {b}" for h, b in FINDINGS) + f"""

## Method

""" + "\n".join(f"- **{k}**: {v}." for k, v in TASK_ABOUT) + f"""

{METHOD}

## Results

""" + "\n".join(md_table(models, p) for p in GROUPS) + f"""
## Same model, two engines

{chr(10).join(pairs)}

## Where the models live

{chr(10).join(storage)}

{STORAGE_NOTE}

## What went wrong along the way

""" + "\n".join(f"- {h} {b}" for h, b in LESSONS) + f"""

## Conclusion

{conclusion}

## Reproducing

```sh
{REPRODUCING}
```

`touch ~/.cache/opencode-agent-bench.pause` pauses a sweep between models with nothing loaded (remove the file to continue).
"""


# ---- html ---------------------------------------------------------------------------------------------------
def esc(s) -> str:
    return html.escape(str(s), quote=True)


def html_bar_rows(models: dict, axis_max: int) -> str:
    out = []
    for prov, (machine, engine, slot, blurb) in GROUPS.items():
        out.append(f'<div class="grp"><span class="sw s{slot}"></span><b>{esc(machine)}</b> · {esc(engine)}<span class="blurb">{esc(blurb)}</span></div>')
        items = sorted_group(models, prov)
        if not items:
            out.append('<div class="row empty"><span class="lab">no results yet</span><span class="track"></span></div>')
        for name, m in items:
            if m["n"] == 0:
                if m["error"]:
                    tip = f"{name}\ndid not load\n{load_err(m)}"
                    out.append(f'<div class="row" tabindex="0" data-tip="{esc(tip)}"><span class="lab">{esc(name)}</span><span class="track">'
                               f'<span class="val" style="left:8px"><span class="g bad" aria-hidden="true">✗</span><span class="num">did not load</span>'
                               f'<span class="sub">{esc(load_err(m))}</span></span></span></div>')
                continue
            full = m["n"] == len(TASKS)
            w = 100 * m["total"] / axis_max
            ok = m["passes"] == m["n"]
            glyph = '<span class="g good" aria-hidden="true">✓</span>' if ok else '<span class="g bad" aria-hidden="true">✗</span>'
            verdict_ = f'{m["passes"]}/{m["n"]} passed' + ("" if full else " · running")
            per_task = ", ".join(
                f'{t} {"✓" if passed(m["tasks"][t]) else "✗"} {fmt_dur(m["tasks"][t]["wall_s"])}'
                + (f' (timeout{", files were right" if m["tasks"][t]["ok"] else ""})' if m["tasks"][t].get("timed_out") else "")
                for t in TASKS if t in m["tasks"])
            out.append(f'<div class="row" tabindex="0" data-tip="{esc(f"{name} · {machine}, {engine}{chr(10)}{verdict_}{chr(10)}{per_task}")}">'
                       f'<span class="lab">{esc(name)}</span><span class="track">'
                       f'<span class="bar s{slot}{"" if full else " part"}" style="width:{w:.2f}%"></span>'
                       f'<span class="val" style="left:calc({w:.2f}% + 8px)">{glyph}<span class="num">{fmt_dur(m["total"])}</span>'
                       f'<span class="sub">{esc(verdict_)}</span></span></span></div>')
    return "\n".join(out)


def html_cell(t: dict | None) -> str:
    if t is None:
        return '<td class="na">·</td>'
    ok = passed(t)
    late = t.get("timed_out") and t["ok"]
    to = (f' <span class="to" title="hit the 10m timeout{"; the files were correct when it was stopped" if late else ""}">timeout</span>'
          if t.get("timed_out") else "")
    return f'<td><span class="g {"good" if ok else "bad"}">{"✓" if ok else "✗"}</span> <span class="n">{fmt_dur(t["wall_s"])}</span>{to}</td>'


def html_table(models: dict, prov: str) -> str:
    machine, engine, slot, _ = GROUPS[prov]
    items = sorted_group(models, prov)
    if not items:
        return ""
    body = []
    for name, m in items:
        if m["n"] == 0:
            if m["error"]:
                body.append(f'<tr><th scope="row">{esc(name)}</th><td colspan="{len(TASKS) + 3}"><span class="g bad">✗</span> '
                            f'did not load: <span class="small">{esc(load_err(m))}</span></td></tr>')
            continue
        # Per-run storage speeds are not shown: the harness's 1 GiB read can come from RAM when the file was read recently.
        on = "external SSD" if m.get("volume", "").startswith("/Volumes/") else "internal disk"
        body.append(f'<tr><th scope="row">{esc(name)}</th>' + "".join(html_cell(m["tasks"].get(t)) for t in TASKS)
                    + f'<td class="n tot">{fmt_dur(m["total"])}</td><td class="n">{fmt_dur(m["load"] or 0)}</td><td class="small">{on}</td></tr>')
    head = "".join(f"<th>{t}</th>" for t in TASKS)
    return (f'<h3><span class="sw s{slot}"></span>{esc(machine)} · {esc(engine)}</h3><div class="scroll"><table><thead><tr><th>Model</th>{head}'
            f'<th>Total</th><th>Load</th><th>Models on</th></tr></thead><tbody>{"".join(body)}</tbody></table></div>')


def html_pairs(models: dict) -> str:
    body = []
    for name, (pa, ka, fa), (kb, fb), note in PAIRS:
        a, b = pair_stats(models, pa, ka), pair_stats(models, "lmstudio", kb)
        if not (a and b):
            continue
        cell = lambda st, fmt, slot: (f'<td><span class="sw s{slot}"></span> <b>{st[0]}/4</b> passed · <span class="n">{fmt_dur(st[1])}</span>'
                                      f'<div class="small">{esc(fmt)}</div></td>')
        body.append(f'<tr><th scope="row">{esc(name)}</th>{cell(a, fa, 2)}{cell(b, fb, 3)}<td>{esc(verdict(a, b, "html"))}</td><td class="small">{esc(note)}</td></tr>')
    if not body:
        return ""
    return ('<section><h2>Same model, two engines</h2><p class="cap">The same model on llama.cpp and on LM Studio, on the same four tasks. '
            'Where the files differ the format is shown, and Gemma 4 31B compares two quantisations.</p><div class="scroll">'
            '<table style="min-width:760px"><thead><tr><th>Model</th><th>llama.cpp</th><th>LM Studio</th><th>Faster</th><th>Reading</th></tr></thead>'
            f'<tbody>{"".join(body)}</tbody></table></div></section>')


def html_engine_section() -> str:
    tps = study_tps()
    if not tps:
        return ""

    def chart(w: str, title: str, blurb: str) -> str:
        axis, st = 80, 20
        ticks = "".join(f'<span style="left:{100 * t / axis:.2f}%">{t}</span>' for t in range(0, axis + 1, st))
        out = [f'<h3>{esc(title)}</h3><p class="cap">{esc(blurb)}</p><div class="card"><div class="chart" style="--gp:{100 * st / axis:.3f}">',
               f'<div class="axis"><span class="unit">tokens per second</span><div class="ticks">{ticks}</div></div>']
        for key, label, slot, base in sorted(ARMS, key=lambda a: -tps[a[0]]["code"]):
            v, mult = tps[key][w], tps[key][w] / tps[base][w]
            sub = "" if key == base else f"{mult:.1f}× its baseline"
            tip = f"{label}\n{v:.1f} tokens per second on {dict(WORKLOADS)[w].lower()}" + (f"\n{mult:.2f}× the same engine without speculation" if key != base else "")
            out.append(f'<div class="row" tabindex="0" data-tip="{esc(tip)}"><span class="lab">{esc(label)}</span><span class="track">'
                       f'<span class="bar s{slot}" style="width:{100 * v / axis:.2f}%"></span><span class="val" style="left:calc({100 * v / axis:.2f}% + 8px)">'
                       f'<span class="num">{v:.1f}</span><span class="sub">{esc(sub)}</span></span></span></div>')
        return "".join(out) + "</div></div>"

    head = "".join(f"<th>{lbl}</th>" for _, lbl in WORKLOADS)
    rows = "".join(f'<tr><th scope="row">{esc(lab)}</th>' + "".join(f'<td class="n">{tps[k][w]:.1f}</td>' for w, _ in WORKLOADS) + "</tr>"
                   for k, lab, _, _ in sorted(ARMS, key=lambda a: -tps[a[0]]["code"]))
    notes = "".join(f"<li><b>{esc(h)}</b> {esc(b)}</li>" for h, b in ENGINE_NOTES)
    return ('<section><h2>Decode speed: MLX against GGUF</h2><p class="cap">This comes from a separate, earlier benchmark of Qwen3.8-27B on the Mac Studio '
            '(32,768 token context, three repetitions, thinking off; the write-up is benchmarks/qwen3.8-27b-mlx-vs-gguf.md in the dotfiles repo). '
            'It measures how fast a model generates text, not whether it can run an agent, so it complements the task results above.</p>'
            + chart("code", "Code generation", "The best case for speculative decoding: output is structured and predictable.")
            + chart("prose", "Free prose", "The worst case: little of the output can be drafted ahead.")
            + f'<h3>All workloads, tokens per second</h3><div class="scroll"><table style="min-width:640px"><thead><tr><th>Engine and mode</th>{head}</tr></thead>'
              f'<tbody>{rows}</tbody></table></div><ul class="find">{notes}</ul></section>')


def render_html(models: dict) -> str:
    s = summary(models)
    maxv = max([m["total"] for m in models.values()] + [200])
    step = 600  # ten minutes
    axis_max = -(-int(maxv / 0.66) // step) * step  # headroom: the longest bar ends near two thirds, so its label fits beside it
    ticks = "".join(f'<span style="left:{100 * t / axis_max:.2f}%">{fmt_dur(t) if t else "0"}</span>' for t in range(0, axis_max + 1, step))
    status = (("Final" if CONCLUSION else "Partial") + f" · LM Studio sweep {s['lm_done']} of {LM_PLANNED} models"
              + (f" · {s['no_load']} did not load" if s["no_load"] else "") + f" · updated {time.strftime('%a %H:%M')}")
    conclusion = ("".join(f"<p>{esc(p)}</p>" for p in CONCLUSION) if CONCLUSION else
                  f'<p class="pending">In progress. The LM Studio sweep has finished {s["lm_done"]} of {LM_PLANNED} models. '
                  'The conclusion and a reflection on the whole exercise go here when it completes.</p>')
    storage = "\n".join(f'<tr><th scope="row">{esc(label)}</th><td class="n">{mbs:,} MB/s</td><td class="n">{fmt_dur(30000 / mbs)}</td>'
                        f'<td class="small">{esc(note)}</td></tr>' for label, mbs, note in STORAGE)
    plain = lambda text: esc(text.replace("`", ""))
    return (TEMPLATE.read_text()
            .replace("__STATUS__", esc(status))
            .replace("__HERO_N__", str(s["perfect"])).replace("__HERO_OF__", str(s["complete"])).replace("__RUNS__", str(s["runs"]))
            .replace("__FINDINGS__", "".join(f"<li><b>{esc(h)}</b> {esc(b)}</li>" for h, b in FINDINGS))
            .replace("__BARS__", html_bar_rows(models, axis_max)).replace("__TICKS__", ticks)
            .replace("__GRID_PCT__", f"{100 * step / axis_max:.3f}")
            .replace("__TABLES__", "\n".join(html_table(models, p) for p in GROUPS))
            .replace("__PAIRS__", html_pairs(models)).replace("__ENGINE__", html_engine_section())
            .replace("__STORAGE_NOTE__", plain(STORAGE_NOTE)).replace("__STORAGE__", storage)
            .replace("__TASKS__", "".join(f"<li><b>{k}.</b> {esc(v)}.</li>" for k, v in TASK_ABOUT))
            .replace("__METHOD__", plain(METHOD))
            .replace("__LESSONS__", "".join(f"<li><b>{plain(h)}</b> {plain(b)}</li>" for h, b in LESSONS))
            .replace("__CONCLUSION__", conclusion))


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--md", type=Path, default=HERE / "opencode-agent-bench.md", help="where to write the write-up (default: %(default)s)")
    ap.add_argument("--html", type=Path, help="also write the single-file HTML page here")
    a = ap.parse_args()
    models = load_models(json.loads(RESULTS.read_text()))
    s = summary(models)
    a.md.write_text(render_md(models))
    print(f"wrote {a.md}: {s['perfect']}/{s['complete']} models perfect, LM Studio {s['lm_done']}/{LM_PLANNED}")
    if a.html:
        page = render_html(models)
        a.html.write_text(page)
        print(f"wrote {a.html} ({len(page) / 1024:.0f} KB)")


if __name__ == "__main__":
    main()
