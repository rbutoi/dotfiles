#!/usr/bin/env python3
"""
relink-new-file — link a file Claude just created in a dotfiles repo into $HOME
================================================================================
Registered as a PostToolUse hook on `Write`. A tracked file takes effect the moment it
is edited, but a *new* one only exists at its repo path until `dot update` links it, so
an agent that writes ~/dev/dotfiles/.config/foo/bar.toml and moves on leaves foo/bar.toml
missing from the live config. This runs the relink for it.

It acts only when all of these hold, so nearly every Write costs one `dot envs` call and
nothing else:
  * the file's real path is inside an environment root (`dot envs --json`; the deepest
    root wins, since profiles/* sit inside the dotfiles root);
  * the environment does not ignore it. The ignore check repeats `Env.ignores` in
    dotfiler (basename regex and path regex, each tested on every prefix of the path)
    from the patterns `dot envs --json` hands over, so a README.md or a tools/ file
    does not trigger a relink that would link nothing;
  * its $HOME counterpart does not exist. An existing one is either the link already
    (a file written into a whole-directory symlink) or a conflict, which `dot update`
    reports and does not overwrite, so there is nothing for it to do.

What it does not cover, on purpose: a rename or delete made through Bash (`dotup` is
still the answer there), and adopting a path that lives only under $HOME, which is
`dot_adopt.py`. It never blocks or fails a tool call: any problem is reported as context
and the exit status stays 0. Standard library only and 3.9-compatible, because a hook
runs with whichever `python3` is first on PATH.
"""

import json
import os
import re
import shutil
import subprocess
import sys


def dot_command():
    return shutil.which("dot") or os.path.expanduser("~/dev/dotfiler/bin/dot")


def say(text):
    json.dump({"hookSpecificOutput": {"hookEventName": "PostToolUse", "additionalContext": text}}, sys.stdout)


def ignored(env, rel):
    ignore = re.compile(env["ignore_regex"], re.I)
    ignore_path = re.compile(env["ignore_path_regex"], re.I)
    parts = rel.split(os.sep)
    for i in range(len(parts)):
        prefix = parts[: i + 1]
        if ignore.match(prefix[-1]) or ignore_path.match("/".join(prefix)):
            return True
    return False


def main():
    try:
        path = json.load(sys.stdin)["tool_input"]["file_path"]
    except (ValueError, KeyError, TypeError):
        return
    real = os.path.realpath(path)
    dot = dot_command()
    try:
        info = json.loads(subprocess.run([dot, "envs", "--json"], capture_output=True, text=True, timeout=10).stdout)
    except (OSError, ValueError, subprocess.SubprocessError):
        return
    home = info["home_dir"]
    roots = [e for e in info["envs"] if real.startswith(os.path.realpath(e["root"]) + os.sep)]
    if not roots:
        return
    env = max(roots, key=lambda e: len(e["root"]))
    rel = os.path.relpath(real, os.path.realpath(env["root"]))
    target = os.path.join(home, rel)
    if ignored(env, rel) or os.path.lexists(target):
        return
    proc = subprocess.run([dot, "update", "--skip-pull"], capture_output=True, text=True, timeout=60)
    if os.path.realpath(target) == real:  # a new directory is linked whole, so the file itself is no link
        say("relink-new-file hook: %s is new in the %s environment, so `dot update --skip-pull` linked it to %s."
            % (rel, env["label"], target))
    else:
        tail = re.sub(r"\x1b\[[0-9;]*m", "", proc.stdout + proc.stderr).strip().splitlines()[-3:]
        say("relink-new-file hook: %s is new in the %s environment but `dot update --skip-pull` did not link it to %s. "
            "Run `dotup` and read its output. Last lines: %s" % (rel, env["label"], target, " | ".join(tail)))


if __name__ == "__main__":
    try:
        main()
    except Exception as e:  # a hook must never fail the tool call it follows
        say("relink-new-file hook crashed: %r" % (e,))
    sys.exit(0)
