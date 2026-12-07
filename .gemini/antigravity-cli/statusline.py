#!/usr/bin/env python3
"""Always-on Antigravity CLI (agy) quota status line script.

Designed to run via `sh -c` from ~/.gemini/antigravity-cli/settings.json
(`statusLine.command` with `stack_with_default: true`). Uses Python 3.9+
standard library only because `sh -c` may resolve macOS's `/usr/bin/python3`
(3.9.6) rather than mise's Python.

Reads the live session state JSON from stdin and renders remaining quota bars
for the active model group (Gemini/Orchestrator or Claude/GPT) with color
thresholds (>35% green, >20% yellow, <=20% bold red + `⚠ LOW`), reset
countdowns, and burn-rate pace deltas (`⇡` overspending / `⇣` headroom vs
window elapsed time). Because `agy`'s stdin `quota` map may omit the 5-hour
bucket, any missing target bucket falls back to `agy usage --json` cached in
`$XDG_CACHE_HOME/agy-statusline-quota.json` (60s TTL, 30s error backoff).
Always exits 0 so `agy` never disables the status line on transient errors.
"""

from __future__ import annotations

import json
import os
import shutil
import subprocess
import sys
import tempfile
import time
from datetime import datetime, timezone
from pathlib import Path
from typing import Any

RESET = "\033[0m"
DIM = "\033[2m"
GREEN = "\033[32m"
YELLOW = "\033[33m"
BOLD_RED = "\033[1;31m"
RED = "\033[31m"

CACHE_TTL_SECONDS = 60.0
ERROR_BACKOFF_SECONDS = 30.0
SUBPROCESS_TIMEOUT_SECONDS = 4.2
NARROW_WIDTH_THRESHOLD = 65
THIRD_PARTY_MARKERS = ("claude", "gpt", "opus", "sonnet", "haiku")
WINDOW_SECONDS = {
    "5h": 5 * 3600,
    "wk": 7 * 86400,
}


def cache_path() -> Path:
    base = os.environ.get("XDG_CACHE_HOME") or str(Path.home() / ".cache")
    return Path(base) / "agy-statusline-quota.json"


def format_duration(seconds: float) -> str:
    if seconds <= 0:
        return "now"
    total = int(seconds)
    if total < 60:
        return "<1m"
    if total < 3600:
        return f"{total // 60}m"
    if total < 86400:
        hours, rem = divmod(total, 3600)
        mins = rem // 60
        return f"{hours}h{mins:02d}m" if mins else f"{hours}h"
    days, rem = divmod(total, 86400)
    hours = rem // 3600
    return f"{days}d{hours}h" if hours else f"{days}d"


def parse_reset_seconds(bucket: dict[str, Any], now: float) -> float | None:
    reset_in = bucket.get("reset_in_seconds")
    if isinstance(reset_in, (int, float)) and reset_in > 0:
        return float(reset_in)
    reset_time = bucket.get("reset_time")
    if isinstance(reset_time, str) and reset_time:
        try:
            dt = datetime.fromisoformat(reset_time.replace("Z", "+00:00"))
            if dt.tzinfo is None:
                dt = dt.replace(tzinfo=timezone.utc)
            if dt.year <= 1970:
                return None
            return max(0.0, dt.timestamp() - now)
        except ValueError:
            return None
    return None


def atomic_write_json(path: Path, data: dict[str, Any]) -> None:
    try:
        path.parent.mkdir(parents=True, exist_ok=True)
        fd, tmp_name = tempfile.mkstemp(prefix=".tmp-", dir=str(path.parent))
        try:
            with os.fdopen(fd, "w", encoding="utf-8") as handle:
                json.dump(data, handle)
            os.replace(tmp_name, path)
        except Exception:
            try:
                os.unlink(tmp_name)
            except OSError:
                pass
    except Exception:
        pass


def load_cache(path: Path) -> dict[str, Any]:
    try:
        with path.open("r", encoding="utf-8") as handle:
            data = json.load(handle)
        if isinstance(data, dict):
            return data
    except Exception:
        pass
    return {}


def find_agy_binary() -> str | None:
    found = shutil.which("agy")
    if found:
        return found
    for candidate in (
        "/opt/homebrew/bin/agy",
        "/usr/local/bin/agy",
        str(Path.home() / ".local" / "bin" / "agy"),
    ):
        if os.path.isfile(candidate) and os.access(candidate, os.X_OK):
            return candidate
    return None


def fetch_usage_buckets() -> dict[str, dict[str, Any]] | None:
    agy_bin = find_agy_binary()
    if not agy_bin:
        return None
    try:
        proc = subprocess.run(
            [agy_bin, "usage", "--json"],
            capture_output=True,
            text=True,
            timeout=SUBPROCESS_TIMEOUT_SECONDS,
            check=False,
        )
    except Exception:
        return None
    if proc.returncode != 0 or not proc.stdout:
        return None
    try:
        payload = json.loads(proc.stdout)
        groups = payload["command"]["data"]["groups"]
    except Exception:
        return None
    if not isinstance(groups, list):
        return None
    buckets: dict[str, dict[str, Any]] = {}
    for group in groups:
        if not isinstance(group, dict):
            continue
        for bucket in group.get("buckets") or []:
            if not isinstance(bucket, dict):
                continue
            bucket_id = bucket.get("id")
            frac = bucket.get("remaining_fraction")
            if isinstance(bucket_id, str) and isinstance(frac, (int, float)):
                entry: dict[str, Any] = {"remaining_fraction": float(frac)}
                reset_time = bucket.get("reset_time")
                if isinstance(reset_time, str):
                    entry["reset_time"] = reset_time
                buckets[bucket_id] = entry
    return buckets or None


def resolve_buckets(
    stdin_quota: dict[str, Any], target_ids: tuple[str, ...], now: float
) -> dict[str, dict[str, Any]]:
    merged: dict[str, dict[str, Any]] = {}
    for k, v in stdin_quota.items():
        if isinstance(v, dict) and isinstance(v.get("remaining_fraction"), (int, float)):
            merged[k] = v

    missing = [bid for bid in target_ids if bid not in merged]
    if not missing:
        return merged

    cpath = cache_path()
    cached = load_cache(cpath)
    raw_buckets = cached.get("buckets")
    cached_buckets: dict[str, Any] = raw_buckets if isinstance(raw_buckets, dict) else {}
    fetched_at = cached.get("fetched_at")
    error_at = cached.get("error_at")

    cache_fresh = isinstance(fetched_at, (int, float)) and (now - fetched_at) < CACHE_TTL_SECONDS
    in_backoff = isinstance(error_at, (int, float)) and (now - error_at) < ERROR_BACKOFF_SECONDS

    fallback_buckets: dict[str, Any] = cached_buckets
    if not cache_fresh and not in_backoff:
        live_buckets = fetch_usage_buckets()
        if live_buckets:
            fallback_buckets = live_buckets
            atomic_write_json(
                cpath,
                {"fetched_at": now, "error_at": 0, "buckets": live_buckets},
            )
        else:
            atomic_write_json(
                cpath,
                {
                    "fetched_at": fetched_at if isinstance(fetched_at, (int, float)) else 0,
                    "error_at": now,
                    "buckets": cached_buckets,
                },
            )

    for bid, entry in fallback_buckets.items():
        if bid not in merged and isinstance(entry, dict):
            if isinstance(entry.get("remaining_fraction"), (int, float)):
                merged[bid] = entry
    return merged


def target_group(payload: dict[str, Any]) -> tuple[tuple[str, str], ...]:
    model = payload.get("model")
    model_str = ""
    if isinstance(model, dict):
        model_str = f"{model.get('id', '')} {model.get('display_name', '')}".lower()
    if any(marker in model_str for marker in THIRD_PARTY_MARKERS):
        return (("3p-5h", "5h"), ("3p-weekly", "wk"))
    return (("gemini-5h", "5h"), ("gemini-weekly", "wk"))


def format_bar(remaining_pct: float) -> str:
    filled = max(0, min(8, round(remaining_pct / 100.0 * 8)))
    return ("█" * filled) + ("░" * (8 - filled))


def format_pace(label: str, frac: float, reset_secs: float | None) -> str:
    window_secs = WINDOW_SECONDS.get(label)
    if window_secs is None or reset_secs is None or not (0 < reset_secs < window_secs):
        return ""
    used_pct = (1.0 - max(0.0, min(1.0, frac))) * 100.0
    elapsed_pct = (window_secs - reset_secs) / window_secs * 100.0
    pace_delta = round(used_pct - elapsed_pct)
    if pace_delta >= 5:
        pace_color = RED if pace_delta >= 15 else YELLOW
        return f" {pace_color}⇡{pace_delta}%{RESET}"
    if pace_delta <= -5:
        return f" {DIM}{GREEN}⇣{abs(pace_delta)}%{RESET}"
    return ""


def render_segment(
    label: str, bucket: dict[str, Any], now: float, show_bar: bool
) -> str:
    frac = float(bucket["remaining_fraction"])
    pct = max(0, min(100, round(frac * 100)))
    if pct > 35:
        color = GREEN
        low_suffix = ""
        reset_color = DIM
    elif pct > 20:
        color = YELLOW
        low_suffix = ""
        reset_color = DIM
    else:
        color = BOLD_RED
        low_suffix = f" {BOLD_RED}⚠ LOW{RESET}"
        reset_color = RED

    bar_part = f" {format_bar(pct)}" if show_bar else ""
    reset_secs = parse_reset_seconds(bucket, now)
    pace_part = format_pace(label, frac, reset_secs)
    reset_part = (
        f" {reset_color}({format_duration(reset_secs)}{pace_part}{reset_color}){RESET}"
        if reset_secs is not None
        else ""
    )
    return f"{label} {color}{bar_part.lstrip()}{' ' if show_bar else ''}{pct}%{RESET}{reset_part}{low_suffix}"


def main() -> int:
    try:
        raw = sys.stdin.read()
        payload = json.loads(raw) if raw.strip() else {}
        if not isinstance(payload, dict):
            payload = {}
    except Exception:
        payload = {}

    now = time.time()
    term_width = payload.get("terminal_width")
    show_bar = not (isinstance(term_width, (int, float)) and term_width > 0 and term_width < NARROW_WIDTH_THRESHOLD)

    targets = target_group(payload)
    raw_quota = payload.get("quota")
    stdin_quota: dict[str, Any] = raw_quota if isinstance(raw_quota, dict) else {}
    buckets = resolve_buckets(stdin_quota, tuple(bid for bid, _ in targets), now)

    segments: list[str] = []
    for bid, label in targets:
        if bid in buckets:
            segments.append(render_segment(label, buckets[bid], now, show_bar))

    if not segments:
        sys.stdout.write(f"{DIM}quota  unavailable{RESET}\n")
        return 0

    sep = f"  {DIM}│{RESET}  "
    sys.stdout.write(f"{DIM}quota{RESET}  {sep.join(segments)}\n")
    return 0


if __name__ == "__main__":
    try:
        raise SystemExit(main())
    except Exception:
        raise SystemExit(0)
