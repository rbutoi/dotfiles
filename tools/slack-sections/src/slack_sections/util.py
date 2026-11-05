"""Constants and small helpers shared by every module."""

import os
import re
import sys
import tempfile
from pathlib import Path
from typing import NoReturn


# The assignment of a channel that is in no custom section: Slack's built-in
# Channels section (or Direct messages, for a DM).
UNSECTIONED = "@unsectioned"


ID_RE = re.compile(r"[CDG][A-Z0-9]{8,}")

# A conversation's notification level: the three choices of Slack's "Notify you
# about..." menu, by the names the config file uses for them.
ALL_POSTS, JUST_MENTIONS, MUTED = "all_posts", "just_mentions", "muted"
LEVELS = (ALL_POSTS, JUST_MENTIONS, MUTED)
LEVEL_LABELS = {ALL_POSTS: "all new posts", JUST_MENTIONS: "just mentions", MUTED: "MUTE AND HIDE"}


def die(msg: str) -> NoReturn:
    print(f"slack_sections: {msg}", file=sys.stderr)
    sys.exit(1)


def normalize_domain(workspace: str) -> str:
    workspace = workspace.strip().removeprefix("https://").rstrip("/")
    return workspace if "." in workspace else f"{workspace}.slack.com"


def normalize_emoji(emoji: str) -> str:
    if len(emoji) >= 3 and emoji.startswith(":") and emoji.endswith(":"):
        return emoji[1:-1]
    return emoji


def atomic_write(path: Path, text: str) -> None:
    real = path.resolve()  # through the dotfiles symlink, so the link itself survives
    real.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=real.parent, prefix=f".{real.name}.")
    with os.fdopen(fd, "w") as f:
        f.write(text)
    os.replace(tmp, real)


def ask(prompt: str) -> str:
    try:
        return input(prompt).strip().lower()
    except EOFError:
        return "q"
