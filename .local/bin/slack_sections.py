#!/usr/bin/env python3
"""Launcher for slack-sections, a uv project at tools/slack-sections in the dotfiles repo.

The project is found through this file's symlink into the repo, so it works from wherever `dot` linked it.
Standard library only, since this runs under whichever python3 is first on PATH.
"""
import os
import sys
from pathlib import Path

project = Path(__file__).resolve().parents[2] / "tools" / "slack-sections"
os.execvp("uv", ["uv", "run", "--quiet", "--project", str(project), "slack-sections", *sys.argv[1:]])
