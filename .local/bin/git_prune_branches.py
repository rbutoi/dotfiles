#!/usr/bin/env python3
# PYTHON_ARGCOMPLETE_OK
"""Launcher for git-prune-branches, a uv project at tools/git-prune-branches in the dotfiles repo.

It stays a `.py` file here, with the marker above, because conf.d/argcomplete.fish finds the commands to
complete by grepping ~/.local/bin/*.py for it. Tab completion works through the exec: the shell's
`_ARGCOMPLETE` variables and fd 8 pass to the program, which answers from its real argparse parser.

The project is found through this file's symlink into the repo, so it works from wherever `dot` linked it.
Standard library only, since this runs under whichever python3 is first on PATH.
"""
import os
import sys
from pathlib import Path

project = Path(__file__).resolve().parents[2] / "tools" / "git-prune-branches"
os.execvp("uv", ["uv", "run", "--quiet", "--project", str(project), "git-prune-branches", *sys.argv[1:]])
