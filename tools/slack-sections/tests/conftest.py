import builtins
import sys
from dataclasses import dataclass
from pathlib import Path

import pytest

from slack_sections import apply, pull, snapshot

from .fake import Fake


@dataclass
class Env:
    fake: Fake
    answers: list[str]  # what the prompts get, in order
    cfg_path: Path
    state_dir: Path


@pytest.fixture
def env(tmp_path, monkeypatch) -> Env:
    fake = Fake()
    answers: list[str] = []
    monkeypatch.setattr(snapshot, "STATE_DIR", tmp_path / "state")
    monkeypatch.setattr(apply, "VERIFY_DELAYS", (0,))
    for module in (apply, pull):
        monkeypatch.setattr(module, "connect", lambda domain: fake)
    monkeypatch.setattr(builtins, "input", lambda prompt="": answers.pop(0))
    monkeypatch.setattr(sys.stdin, "isatty", lambda: True)
    return Env(fake, answers, tmp_path / "work.toml", tmp_path / "state")
