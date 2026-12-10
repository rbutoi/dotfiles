#!/usr/bin/env python3
"""Claude Code WorktreeCreate / WorktreeRemove hook: jj workspaces for its worktree features.

Makes `claude --worktree <name>`, EnterWorktree and worktree-isolated subagents create jj workspaces
in a jj repo, and git worktrees elsewhere. Reads the hook's JSON on stdin; WorktreeCreate prints the
new path on stdout. README.md has the registration entry, why a configured hook has to cover git too,
and why this is a settings hook rather than a plugin. Standard library only and 3.9-compatible: a
hook runs with whatever python3 is first on PATH, which can be the system one.

Three more commands, for ending a jj workspace's life (README.md, "Finished workspaces" and "Landing
a workspace"): `prune [--dry-run] [--yes]` lists and removes workspaces whose work is already
elsewhere, `land [<workspace>]` folds one's work into `default` and removes it, and `nudge` is a
SessionStart hook that says in one line when there are any finished ones.
"""
import fcntl
import functools
import glob
import json
import os
import re
import shutil
import signal
import subprocess
import sys
import time

# Matches Claude's own worktree branches, so the hook's and the built-in's are interchangeable.
BRANCH_PREFIX = "worktree-"

# `prune` and the session-start nudge leave a workspace alone this long after its last change, so one
# just made (which has nothing unique either) is never offered for removal. Seconds; tests set it to 0.
IDLE_SECONDS = int(os.environ.get("WORKTREE_HOOK_IDLE_SECONDS", "900"))


# The package managers whose `dev` script `land` stops in a workspace before deleting it
# (`stop_dev_servers`), and how long a stopped one gets to exit on SIGTERM before SIGKILL, in seconds.
PACKAGE_MANAGERS = ("pnpm", "npm", "yarn", "bun")
STOP_GRACE_SECONDS = 5


# Where mise looks for a config in a directory, relative to it. A config that is not trusted at its
# path makes mise fail outright, so each of these has to go from a directory that is about to be
# deleted (see `discard`). Environment-specific variants (`mise.dev.toml`) are only read when
# MISE_ENV selects them, and `.tool-versions` is not trust-gated, so neither is listed.
MISE_CONFIGS = (
    "mise.toml", ".mise.toml", "mise.local.toml", ".mise.local.toml",
    ".config/mise.toml",
    ".config/mise/config*.toml", ".config/mise/conf.d/*.toml",
    "mise/config*.toml", "mise/conf.d/*.toml",
    ".mise/config*.toml", ".mise/conf.d/*.toml",
)


class Fail(Exception):
    """A failure to report as `error: <message>` and exit 1."""


def die(message):
    raise Fail(message)


def warn(message):
    print("warning: " + message, file=sys.stderr)


def run(argv, cwd=None):
    """Run a command and capture its output. A missing binary or directory reads as a failed command
    (127), so "is this a jj repo?" is a question with a plain answer."""
    try:
        return subprocess.run(argv, cwd=cwd, capture_output=True, encoding="utf-8", errors="replace")
    except OSError as e:
        return subprocess.CompletedProcess(argv, 127, "", str(e))


def git(root, *args):
    return run(["git", "-C", root, *args])


def jj(cwd, *args):
    return run(["jj", "--no-pager", *args], cwd=cwd)


def out(proc):
    """A command's stdout, stripped, or None if it failed."""
    return proc.stdout.strip() if proc.returncode == 0 else None


def must(proc, what):
    """`proc`, or a Fail carrying its stderr."""
    if proc.returncode:
        die(proc.stderr.strip() or what + " failed")
    return proc


# ---- jj -------------------------------------------------------------------------------------


def jj_root(cwd, name=None):
    """The root of the current workspace (or of the one called `name`), or None outside a jj repo."""
    return out(jj(cwd, "workspace", "root", *(["--name", name] if name else [])))


def jj_log(cwd, revset, template):
    """`jj log` for a revset, stripped, or None if jj fails: in a stale workspace, say."""
    return out(jj(cwd, "log", "--no-graph", "-r", revset, "-T", template))


def jj_has(cwd, revset):
    return bool(jj_log(cwd, revset, "1"))


def jj_ids(cwd, revset):
    ids = jj_log(cwd, revset, 'commit_id ++ "\n"')
    return None if ids is None else ids.split()


def anchors(at):
    """What keeps a commit alive without workspace `at`: trunk, any bookmark, and every other
    workspace's working copy. Two questions are asked of it and differ on purpose. Removing a
    workspace asks only whether its `@` would be lost, since committed work stays reachable after
    `forget`. `prune` asks whether anything is left to come back for, which is stricter."""
    return "trunk() | bookmarks() | remote_bookmarks() | (working_copies() ~ %s)" % at


def unique_revset(at):
    """The non-empty commits of workspace `at` that exist nowhere else."""
    return "heads((::%s ~ ::(%s)) & ~empty())" % (at, anchors(at))


def as_workspace(cwd, name, path, query):
    """`query(dir, at)` asked from inside workspace `name`, which snapshots it so edits since count.
    A stale workspace can't be asked, but the repo still records its working copy, so ask from `cwd`
    about `name@`. That can miss edits made since, so it may suggest a removal but never justifies
    one: `prune` brings the workspace up to date and asks from inside again before it removes."""
    result = query(path, "@")
    return result if result is not None else query(cwd, name + "@")


@functools.lru_cache(maxsize=None)
def trunk_context(cwd):
    """(git dir, trunk commit, trunk's tree), or None when there is no trunk (it then resolves to the
    root commit) or no git store to ask."""
    trunk = jj_ids(cwd, "trunk() ~ root()")
    gitdir = out(jj(cwd, "git", "root"))
    if not trunk or not gitdir:
        return None
    tree = out(run(["git", "--git-dir", gitdir, "rev-parse", trunk[0] + "^{tree}"]))
    return (gitdir, trunk[0], tree) if tree else None


def in_trunk_by_content(cwd, ids):
    """Whether merging each commit into trunk changes nothing: its work is already there under other
    commit ids, as after a squash or rebase merge, where ancestry can't tell. A merge that conflicts
    counts as not contained, so doubt keeps the workspace."""
    context = trunk_context(cwd)
    return context is not None and all(
        out(run(["git", "--git-dir", context[0], "merge-tree", "--write-tree", context[1], i])) == context[2]
        for i in ids)


def finished(cwd, name, path):
    """Why workspace `name` can go without losing anything, or None if that can't be shown. Emptiness
    proves nothing: an empty `@` can sit on unmerged commits, and a merged workspace's `@` can be a
    real commit. What matters is whether any non-empty commit of it exists nowhere else."""
    unique = as_workspace(cwd, name, path, lambda d, at: jj_ids(d, unique_revset(at)))
    if unique is None:
        return None
    if not unique:
        return "already in the main line"
    if in_trunk_by_content(cwd, unique):
        return "already in trunk (same content)"
    return None


def workspaces(cwd):
    """(name, root, last change as recorded) for each workspace of the repo at `cwd`, or None if jj
    can't list them. One call, so a recent change rules a workspace out without asking it anything:
    the recorded time can only be older than the real one."""
    template = 'name ++ "\t" ++ root ++ "\t" ++ target.committer().timestamp().format("%s") ++ "\n"'
    listing = out(jj(cwd, "workspace", "list", "-T", template))
    if listing is None:
        return None
    return [(n, r, int(t)) for n, r, t in (line.split("\t") for line in listing.splitlines())]


def busy_dirs():
    """The working directory of every running process, or None if lsof can't say."""
    listing = run(["lsof", "-d", "cwd", "-Fn"]).stdout
    return [line[1:] for line in listing.splitlines() if line.startswith("n")] or None


def within(real, d):
    """Whether directory `d` is the (already realpath'd) directory `real` or below it."""
    return d == real or d.startswith(real + os.sep)


def in_use(path, busy):
    """Whether a running process is inside `path`. Unknown use counts as in use: removing a directory
    under a live session is the one thing worse than leaving a finished workspace around."""
    real = os.path.realpath(path)
    return busy is None or any(within(real, d) for d in busy)


def processes():
    """{pid: (parent pid, state, command line)} for every process, or None if ps can't say."""
    listing = out(run(["ps", "-axo", "pid=,ppid=,stat=,args="]))
    if listing is None:
        return None
    table = {}
    for line in listing.splitlines():
        fields = line.split(None, 3)
        if len(fields) >= 3:
            table[int(fields[0])] = (int(fields[1]), fields[2], fields[3] if len(fields) > 3 else "")
    return table


def cwds():
    """{pid: working directory} for every process lsof can see, or None if lsof can't say. Read
    whatever the exit status, as `busy_dirs` does: lsof exits 1 when some process is unreadable."""
    found, pid = {}, None
    for line in run(["lsof", "-d", "cwd", "-Fpn"]).stdout.splitlines():
        if line.startswith("p"):
            pid = int(line[1:])
        elif line.startswith("n") and pid is not None:
            found[pid] = line[1:]
    return found or None


def runs_dev_script(command):
    """Whether a command line is a package manager running its `dev` script: `pnpm dev`, `npm run dev`,
    `node …/pnpm.cjs dev`, with any arguments after. The manager has to be the program or the script
    an interpreter runs (the first two words), so a mention further along — `jj describe -m "pnpm
    dev"` — is not one."""
    words = command.split()
    for i, word in enumerate(words[:2]):
        if re.sub(r"\.[cm]?js$", "", os.path.basename(word)) in PACKAGE_MANAGERS:
            rest = words[i + 1:]
            return (rest[1:2] if rest[:1] == ["run"] else rest[:1]) == ["dev"]
    return False


def stop_dev_servers(path):
    """Stop every dev server running in the workspace at `path`, and everything it started, before
    the directory is deleted. Without asking: landing is the request to be done with the workspace,
    and a server left running keeps writing into it — Vite recreates `.vite/` in the deleted
    directory, so the workspace comes back as debris. A server is a package manager's `dev` script
    (`runs_dev_script`) whose working directory is inside the workspace; nothing else there is
    touched — not a shell, an editor or a Claude session, and never this process or its ancestors."""
    table, dirs = processes(), cwds()
    if table is None or dirs is None:
        warn("could not tell whether a dev server is running in %s; one that is will write files "
             "back into it" % tilde(path))
        return
    real = os.path.realpath(path)
    spared, pid = set(), os.getpid()
    while pid in table and pid not in spared:
        spared.add(pid)
        pid = table[pid][0]
    roots = [p for p, (_, _, command) in table.items()
             if p not in spared and within(real, dirs.get(p, "")) and runs_dev_script(command)]
    if not roots:
        return
    children = {}
    for p, (parent, _, _) in table.items():
        children.setdefault(parent, []).append(p)
    tree, todo = [], list(roots)
    while todo:
        p = todo.pop()
        if p not in tree and p not in spared:
            tree.append(p)
            todo.extend(children.get(p, []))

    def alive(pids):
        # A zombie has exited and is only waiting for its parent to read its status.
        now = processes() or {}
        return [p for p in pids if p in now and not now[p][1].startswith("Z")]

    def send(pids, sig):
        for p in pids:
            try:
                os.kill(p, sig)
            except OSError:  # gone already, or not ours to signal
                pass

    send(tree, signal.SIGTERM)
    deadline = time.time() + STOP_GRACE_SECONDS
    while alive(tree) and time.time() < deadline:
        time.sleep(0.1)
    send(alive(tree), signal.SIGKILL)
    for p in roots:
        print("stopped `%s` (pid %d), running in %s" % (table[p][2], p, tilde(path)))


def finished_workspaces(cwd):
    """(name, path, reason) for each secondary workspace of the repo at `cwd` that is finished, has
    not changed within IDLE_SECONDS and is not in use by any process."""
    found = []
    busy, looked = None, False
    for name, path, changed in workspaces(cwd) or []:
        if name == "default" or time.time() - changed < IDLE_SECONDS:
            continue
        reason = finished(cwd, name, path)
        if not reason:
            continue
        if not looked:  # a scan of every process, so only once something looks finished
            busy, looked = busy_dirs(), True
        if not in_use(path, busy):
            found.append((name, path, reason))
    return found


def jj_name(raw):
    """A workspace name becomes a directory and a workspace id, so keep it boring."""
    return re.sub(r"^[^A-Za-z0-9]+", "", re.sub(r"[^A-Za-z0-9._-]", "-", raw))


def create_jj(cwd, root, raw_name):
    """Create the workspace for `raw_name` as a flat sibling of the main checkout, or re-enter it."""
    name = jj_name(raw_name)
    if not name:
        die("'%s' cannot be used as a workspace name" % raw_name)
    # Re-entering a workspace that exists is a resume, as in git. `default` is the main checkout,
    # never a worktree to hand back.
    existing = jj_root(cwd, name)
    if existing and name == "default":
        die("a workspace named 'default' already exists: it is the main checkout")
    if existing:
        return existing

    # Sibling names hang off the MAIN checkout, not off whichever workspace this ran in: from
    # `app-foo`, a new `bar` would otherwise be `app-foo-bar` instead of a flat `app-bar`. `default`
    # is the main checkout; a repo whose workspaces were renamed has none, so the current one anchors.
    path = "%s-%s" % (jj_root(cwd, "default") or root, name)
    # A tool whose cwd was a removed workspace (a shell, a package install) recreates its directory,
    # and `jj workspace add` refuses to add over it. A tree of empty directories holds nothing, so it
    # is removed; anything with a file in it is someone's work and stays, and the name is refused.
    if os.path.lexists(path):
        if has_non_dir(path):
            die("path already exists and holds files: " + path)
        shutil.rmtree(path)
    # In a colocated repo `jj workspace add` makes a git worktree first, and a creation that dies
    # after that leaves it registered with no jj workspace behind it; git then refuses the path as
    # "missing but already registered". `jj workspace forget` clears a registration it owns, so one
    # still here at a path with nothing on it is an orphan. Prune only for that case: prune also
    # forgets every other missing worktree, which is not ours to touch.
    main = jj_root(cwd, "default") or root
    if os.path.realpath(path) in {os.path.realpath(p) for p in registered_worktrees(main)}:
        git(main, "worktree", "prune")

    # `@-` is ambiguous when @ is an empty merge: it means both parents, and building on either
    # drops the other side of the join. The merge itself holds no work and carries both lines, so
    # sealing it (`jj new` leaves it behind as a real commit, same tree) makes `@-` nameable again.
    if jj_has(cwd, "@ & merges() & empty()"):
        must(jj(cwd, "new"), "jj new")
    # Exactly one commit, or `jj workspace add -r` would quietly make a merge its working copy.
    parents = (out(jj(cwd, "log", "--no-graph", "-r", "@-", "-T", 'change_id.shortest() ++ "\\n"')) or "").split()
    if len(parents) != 1:
        die("'@-' must resolve to exactly one commit, got: %s" % (" ".join(parents) or "nothing"))
    must(jj(cwd, "workspace", "add", "--name", name, "-r", parents[0], path), "jj workspace add")
    return path


def discard(path, into=None):
    """Delete a directory without making anyone wait for it: rename it out of the way, which is
    instant, and let `rm -rf` finish in the background. A workspace with node_modules can take tens of
    seconds to delete, and nothing needs its files again. The rename lands in `into`, by default the
    directory's parent, which must be on the same filesystem."""
    parent, base = os.path.split(path.rstrip(os.sep))
    trash = os.path.join(into or parent, ".%s.removing-%d" % (base, os.getpid()))
    os.rename(path, trash)
    # A session's shell can be left standing in the renamed directory until its cwd is reset, and
    # mise refuses to read a config it has not trusted at that new path, so every hook that fires in
    # the meantime fails with "not trusted". Without a config there, mise reads none and carries on.
    for pattern in MISE_CONFIGS:
        for config in glob.glob(os.path.join(glob.escape(trash), pattern)):
            try:
                os.remove(config)
            except OSError:
                pass
    subprocess.Popen(["rm", "-rf", trash], stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL,
                     start_new_session=True)


def unreadable(path):
    """Why jj can't read the workspace at `path`: in practice it is stale (its commits were rebased
    from another workspace), and the fix is in jj's own hint."""
    proc = jj(path, "status")
    return "could not read the jj workspace at %s (stale? run `jj workspace update-stale` in it): %s" % (
        path, (proc.stderr.strip().splitlines() or [""])[0])


def tilde(path):
    """`path` with the home directory shortened, for messages."""
    return path.replace(os.path.expanduser("~"), "~")


def forget_and_discard(cwd, name, path):
    """Forget workspace `name` and delete its directory. `cwd` is the workspace to run `forget` from:
    the one being removed, or `default` when removing it has just made it stale."""
    must(jj(cwd, "workspace", "forget", name), "jj workspace forget")
    discard(path)


def remove_jj(path):
    """Forget and delete the jj workspace rooted at `path`, unless that would lose work."""
    # The workspace's name isn't its directory's (the sibling name is the repo's plus the name's), so
    # find it by root.
    rows = workspaces(path)
    if rows is None:
        die(unreadable(path))
    physical = os.path.realpath(path)
    name = next((n for n, root, _ in rows if root == physical), None)
    if name is None:
        die("no jj workspace is rooted at " + path)
    if name == "default":
        die("refusing to remove the main checkout (%s)" % path)
    # Uncommitted changes are the one lossy case: `forget` leaves every commit in the repo, so
    # committed work survives the delete. jj only records a working copy when a command runs with
    # that workspace as its cwd, so ask from inside it, which snapshots first, and a stale one fails
    # here instead of reading as clean. `@` counts only if it exists nowhere else: a non-empty `@`
    # already in the main line, or whose work is already in trunk, loses nothing.
    dirty = jj_ids(path, "(@ & ~empty()) ~ ::(%s)" % anchors("@"))
    if dirty is None:
        die(unreadable(path))
    if dirty and not in_trunk_by_content(path, dirty):
        die("refusing to delete workspace '%s': it has uncommitted changes (%s). "
            "Commit or abandon them first." % (name, path))
    forget_and_discard(path, name, path)


# ---- git ------------------------------------------------------------------------------------


def git_name(raw):
    """The name also becomes a branch and ONE directory under .claude/worktrees, so a '/' is
    flattened to '+' as Claude does (a nested path would land inside another worktree), and leading
    punctuation goes, which also stops `..` climbing out. git itself judges what is left."""
    flat = re.sub(r"[^A-Za-z0-9._+-]", "-", raw.replace("/", "+"))
    return re.sub(r"^[^A-Za-z0-9]+", "", flat)


def git_common_dir(path):
    return out(git(path, "rev-parse", "--path-format=absolute", "--git-common-dir"))


def git_root(path):
    """The repo's main worktree root, also when standing in a linked worktree."""
    common = git_common_dir(path)
    if common is None:
        return None
    if common.endswith("/.git"):
        return common.removesuffix("/.git")
    return out(git(path, "rev-parse", "--show-toplevel"))


def registered_worktrees(root):
    listing = git(root, "worktree", "list", "--porcelain").stdout
    return {line.removeprefix("worktree ") for line in listing.splitlines() if line.startswith("worktree ")}


def has_non_dir(path):
    """Whether anything under `path` is not a directory. os.walk reports a symlink to a directory
    among the directories, so those are checked for separately: a link is something to keep."""
    if not os.path.isdir(path) or os.path.islink(path):
        return True
    for dirpath, dirnames, filenames in os.walk(path):
        if filenames or any(os.path.islink(os.path.join(dirpath, d)) for d in dirnames):
            return True
    return False


def free_path(root, path, registered):
    """Make `path` free to `git worktree add` into. Two things can occupy it without being a
    worktree."""
    # A worktree deleted by hand leaves its registration behind, and git then refuses both the path
    # and the branch until it is pruned. Prune only for that case: it also forgets every other
    # missing worktree (an unmounted drive's, say), which is not ours to touch otherwise. (`add -f`
    # would avoid the prune, but also overrides "branch is checked out elsewhere".)
    if not os.path.lexists(path):
        if path in registered:
            git(root, "worktree", "prune")
        return
    # Debris: a tool whose cwd was a removed worktree (a package install, say) recreated the
    # directory, and git refuses to add over it. A tree of empty directories is removed; anything
    # holding a file is moved into the repo's .git, where nothing scans or commits it and no file is
    # lost. The pid keeps two runs within the same second from landing in one directory.
    if not has_non_dir(path):
        shutil.rmtree(path)
        return
    aside = os.path.join(git_common_dir(root), "orphaned-worktrees",
                         "%s-%d-%d" % (os.path.basename(path), time.time(), os.getpid()))
    os.makedirs(os.path.dirname(aside), exist_ok=True)
    shutil.move(path, aside)
    warn("moved the leftover directory at %s to %s" % (path, aside))


def resolve_base(root):
    """Where a new git worktree starts: origin's default branch, freshly fetched, unless settings say
    `worktree.baseRef: head`. No origin, or one that can't be reached, means the local HEAD."""
    try:
        with open(os.path.expanduser("~/.claude/settings.json")) as f:
            if json.load(f).get("worktree", {}).get("baseRef") == "head":
                return "HEAD"
    except (OSError, ValueError, AttributeError):
        pass
    # `git remote add` (unlike clone) leaves origin/HEAD unset, hence the guesses after it.
    default = out(git(root, "symbolic-ref", "--short", "refs/remotes/origin/HEAD"))
    for ref in (default, "origin/main", "origin/master"):
        if ref and git(root, "show-ref", "--verify", "--quiet", "refs/remotes/" + ref).returncode == 0:
            fetched = git(root, "fetch", "--quiet", "origin", ref.removeprefix("origin/"))
            return ref if fetched.returncode == 0 else "HEAD"
    return "HEAD"


def create_git(cwd, raw_name):
    """Create the git worktree for `raw_name` under .claude/worktrees, or re-enter it."""
    root = git_root(cwd) or die("not a jj or git repository: " + cwd)
    name = git_name(raw_name)
    branch = BRANCH_PREFIX + name
    path = os.path.join(root, ".claude", "worktrees", name)
    registered = registered_worktrees(root)

    # `--worktree <name>` re-enters a worktree that is already there — whatever branch it is on —
    # rather than failing because the name is taken. `worktree list` prints physical paths.
    if name and os.path.isdir(path) and os.path.realpath(path) in registered:
        finish_filling(root, path)
        relocate_rush(path)
        return path
    if not name or git(root, "check-ref-format", "refs/heads/" + branch).returncode:
        die("'%s' cannot be used as a worktree name" % raw_name)
    free_path(root, path, registered)

    # A surviving branch keeps its commits: check it out again, since `-b` refuses to reuse a name.
    reuse = git(root, "show-ref", "--verify", "--quiet", "refs/heads/" + branch).returncode == 0
    args = [path, branch] if reuse else ["-b", branch, path, resolve_base(root)]
    cow = shutil.which("git-cow")
    if cow:
        empty_rush_recycler(root)
    # git-cow takes `git worktree add`'s arguments and makes a copy-on-write clone.
    added = git(root, *(["cow", "add"] if cow else ["worktree", "add"]), *args)
    if added.returncode and not reuse:
        # `add -b` makes the branch before anything else can fail (an unwritable parent, a full
        # disk), so a failure must not strand a branch with no worktree for the next attempt.
        git(root, "branch", "-D", branch)
    must(added, "git worktree add")
    relocate_rush(path)
    return path


def finish_filling(root, path):
    """Complete the worktree at `path` if its creation stopped before writing the index."""
    index = out(git(path, "rev-parse", "--path-format=absolute", "--git-path", "index"))
    if not index or os.path.exists(index):
        return
    # A fill still running holds git-cow's template lock.
    lock = os.path.join(os.path.dirname(path), ".git-cow", ".%s.lock" % os.path.basename(root))
    try:
        with open(lock) as f:
            fcntl.flock(f, fcntl.LOCK_EX)
    except OSError:
        pass
    if os.path.exists(index):
        return
    warn("the creation of %s stopped before it finished; restoring its files from HEAD" % path)
    # The mixed reset builds the index and hashes the files already there; the hard one then writes
    # only those that are missing or differ.
    must(git(path, "reset", "-q"), "git reset")
    must(git(path, "reset", "--hard", "-q"), "git reset --hard")


def empty_rush_recycler(root):
    """Delete Rush's trash folder in the checkout git-cow clones ignored folders from."""
    recycler = os.path.join(root, "common", "temp", "rush-recycler")
    if os.path.isdir(recycler) and not os.path.islink(recycler):
        try:
            # Into .git, which git-cow never clones.
            discard(recycler, into=git_common_dir(root))
        except OSError as e:
            warn("could not empty %s: %s" % (recycler, e))


def relocate_rush(path):
    """Point a cloned rush install's recorded checkout path at the worktree at `path`."""
    path = os.path.realpath(path)
    temp = os.path.join(path, "common", "temp")
    flag = os.path.join(temp, "last-install.flag")
    state = os.path.join(temp, "node_modules", ".pnpm-workspace-state-v1.json")
    try:
        with open(flag) as f:
            old = json.load(f)["rushJsonFolder"]
        if old == path:
            return
        with open(state) as f:
            projects = json.load(f)["projects"]
    except (OSError, ValueError, KeyError, TypeError):
        return
    pnpm = os.path.join(temp, "node_modules", ".pnpm")
    # A store package's dependencies are symlinks to other packages, so only real folders count.
    packages = [d for pattern in ("*/node_modules/*", "*/node_modules/@*/*")
                for d in glob.glob(os.path.join(glob.escape(pnpm), pattern)) if not os.path.islink(d)]
    owners = [os.path.join(path, os.path.relpath(p, old)) for p in projects] + [pnpm] + packages
    files = [f for o in owners for f in glob.glob(os.path.join(glob.escape(o), "node_modules", ".bin", "*"))]
    # The flag last: it says the rewrite is done, so one cut short is redone on re-entry.
    files += [state, os.path.join(temp, "pnpmfileSettings.json"), flag]
    # The old root only as a whole path component, so `<old>2/...` is left alone.
    pattern = re.compile(re.escape(old.encode()) + rb'(?=[/"])')
    for name in files:
        try:
            with open(name, "rb") as f:
                data = f.read()
            new = pattern.sub(lambda _: path.encode(), data)
            if new != data:
                with open(name, "wb") as f:
                    f.write(new)
        except OSError:
            pass


def remove_git(path):
    root = git_root(path)
    if root is None:
        return
    branch = out(git(path, "rev-parse", "--abbrev-ref", "HEAD")) or ""
    # A worktree moved onto a branch this hook did not name (a feature branch, or a detached HEAD)
    # holds work someone comes back to, even when it is all committed and pushed, so it stays.
    if not branch.startswith(BRANCH_PREFIX):
        die("left in place: it is on %s, not a branch this hook created; remove it yourself with "
            "`git worktree remove %s` when it is finished" % (branch or "no branch", path))
    admin = deletable_in_background(path)
    if admin:
        discard(path)
        shutil.rmtree(admin)
    else:
        # No --force: git refuses a worktree with uncommitted files, mirroring the jj side.
        must(git(root, "worktree", "remove", path), "git worktree remove")
    # `-d` keeps the branch if it has unmerged commits.
    git(root, "branch", "-d", branch)


def deletable_in_background(path):
    """The admin directory of the linked worktree rooted at `path` when deleting it is all that
    `git worktree remove` would do (clean, unlocked, no submodules), else None."""
    dirs = out(git(path, "rev-parse", "--path-format=absolute", "--git-common-dir", "--git-dir", "--show-toplevel"))
    if not dirs:
        return None
    common, admin, top = dirs.splitlines()
    if (os.path.dirname(admin) != os.path.join(common, "worktrees") or top != os.path.realpath(path)
            or any(os.path.exists(os.path.join(admin, f)) for f in ("locked", "modules"))):
        return None
    return admin if out(git(path, "status", "--porcelain", "--ignore-submodules=none")) == "" else None


# ---- hook -----------------------------------------------------------------------------------


def hook(event):
    kind = event.get("hook_event_name")
    cwd = event.get("cwd") or ""
    if kind == "WorktreeCreate":
        raw_name = event.get("name") or ""
        root = jj_root(cwd)
        print(create_jj(cwd, root, raw_name) if root else create_git(cwd, raw_name))
    elif kind == "WorktreeRemove":
        path = event.get("worktree_path") or ""
        if not os.path.isdir(path):
            return
        if jj_root(path):
            remove_jj(path)
        else:
            remove_git(path)
    else:
        die("unsupported hook event: %r" % kind)


def update_stale(cwd, path):
    """Bring the workspace at `path` up to date, or fail if that saved edits jj never snapshotted. jj
    keeps those in a commit of their own, a stray head that nothing else points at, so removing the
    directory afterwards would strand them unannounced. A current workspace is left alone: asking
    it anything snapshots its edits, and those would otherwise read as saved by the update."""
    if jj_has(path, "@"):
        return
    before = set(jj_ids(cwd, "heads(all())") or [])
    must(jj(path, "workspace", "update-stale"), "jj workspace update-stale")
    saved = [i for i in jj_ids(cwd, "heads(all()) & ~empty()") or [] if i not in before]
    if saved:
        die("its unsnapshotted edits were saved as %s (`jj log -r %s`); look them over, then try again"
            % (", ".join(i[:12] for i in saved), saved[0][:12]))


def still_finished(cwd, name, path):
    """Asked again just before removal: removing one workspace changes what the others hang on (two
    that hold the same unmerged commit each look finished while the other exists), and a session may
    have started since. Only this workspace is looked at, not the whole repo."""
    return bool(finished(cwd, name, path)) and not in_use(path, busy_dirs())


def prune(args):
    """List the finished jj workspaces of this repo and remove them on request."""
    unknown = [a for a in args if a not in ("--dry-run", "--yes")]
    if unknown:  # a mistyped safety flag must not become "remove everything"
        die("unknown option %s (prune takes --dry-run and --yes)" % unknown[0])
    dry, yes = "--dry-run" in args, "--yes" in args
    cwd = os.getcwd()
    if not jj_root(cwd):
        die("not inside a jj repo")
    found = finished_workspaces(cwd)
    if not found:
        print("no finished workspaces")
        return
    width = max(len(name) for name, _, _ in found)
    print("%d finished workspace%s:" % (len(found), "" if len(found) == 1 else "s"))
    for name, path, reason in found:
        print("  %-*s  %s  (%s)" % (width, name, tilde(path), reason))
    if dry:
        return
    each = False
    if not yes:
        if not sys.stdin.isatty():
            print("not removing anything: there is no terminal to ask on (pass --yes to remove them all)")
            return
        answer = input("Remove %s? [y/N/s(elect)] " % ("it" if len(found) == 1 else "them all")).strip().lower()
        if answer not in ("y", "s"):
            return
        each = answer == "s"
    for name, path, _ in found:
        if each and input("  remove %s? [y/N] " % name).strip().lower() != "y":
            continue
        try:
            if not still_finished(cwd, name, path):
                die("it is no longer finished")
            update_stale(cwd, path)  # a no-op on a current workspace
            remove_jj(path)
            print("  removed " + name)
        except Fail as e:
            print("  kept %s: %s" % (name, e))


def session_isolated_to(path):
    """Whether the Claude Code session running this is isolated to the workspace at `path`.

    Claude Code appends a `worktree-state` record to the session's transcript whenever the session
    enters a worktree (`worktreeSession.worktreePath`) and a null one when it leaves, so the last one
    is the answer. The transcript is `<config dir>/projects/*/<CLAUDE_CODE_SESSION_ID>.jsonl`, found
    by session id because its folder is named after wherever the session started. Nothing in the
    session's environment says it: the id is the only handle, and outside a session there is none.
    Unreadable or unrecognised means no, so this can never stop a landing."""
    sid = os.environ.get("CLAUDE_CODE_SESSION_ID")
    if not sid:
        return False
    config = os.environ.get("CLAUDE_CONFIG_DIR") or os.path.expanduser("~/.claude")
    state = None
    try:
        found = os.path.join(glob.escape(config), "projects", "*", glob.escape(sid) + ".jsonl")
        for transcript in glob.glob(found):
            with open(transcript, errors="replace") as f:
                for line in f:
                    if '"worktree-state"' in line:
                        record = json.loads(line)
                        if record.get("type") == "worktree-state":
                            state = record.get("worktreeSession")
        bound = state["worktreePath"] if state else None
    except (OSError, ValueError, KeyError, TypeError, AttributeError):
        return False
    return bool(bound) and os.path.realpath(bound) == os.path.realpath(path)


def land(args):
    """Fold a workspace's work into `default` and remove the workspace: the end of being parallel.

    Everything that rewrites commits runs from inside `default`, because a rewrite is what makes a
    workspace stale and the only working copy that may move is the one it runs in. The workspace is
    forgotten afterwards, so nothing is left stale. Its stack goes onto `default`'s parent, then
    `default`'s own `@` moves on top, carrying any uncommitted work it holds. Nothing is changed
    until everything that could refuse has been asked, and a landing that conflicts, with the stack
    or with that work, is undone to the operation before it. Once it has held, the workspace's dev
    servers are stopped (`stop_dev_servers`) so none writes into the directory after it is deleted."""
    if len(args) > 1 or any(a.startswith("-") for a in args):
        die("usage: worktree-hook.py land [<workspace>] (the workspace you are in, by default)")
    cwd = os.getcwd()
    here = jj_root(cwd)
    if not here:
        die("not inside a jj repo")
    main = jj_root(cwd, "default") or die("this repo has no 'default' workspace to land into")
    # A rewritten workspace is stale, and default's may be the one: bring it up to date first.
    update_stale(main, main)
    rows = workspaces(main) or die(unreadable(main))
    here = os.path.realpath(here)
    name = args[0] if args else next((n for n, root, _ in rows if root == here), None)
    path = next((root for n, root, _ in rows if n == name), None)
    if path is None:
        die("no workspace named '%s'" % name if name else "no jj workspace is rooted at " + here)
    if name == "default":
        die("'default' is where work lands; run this from a secondary workspace, or name one")

    # The workspace's `@` must be empty: a non-empty one holds work that landing would have to carry
    # or drop, and that is for a person to decide. The one exception is a `@` that has been
    # described: that is a finished commit still sitting in the working copy, so it is committed
    # with `jj new`, run in the workspace itself so no other working copy goes stale. Undescribed
    # changes are still refused. `default`'s `@` may hold work: the landing goes underneath it, and
    # it is carried on top (below) -- or the landing is undone if the two conflict.
    update_stale(main, path)
    held = jj_ids(path, "@ & ~empty()")
    if held is None:
        die(unreadable(path))
    if held and not jj_has(path, '@ & ~description(exact:"")'):
        die("workspace '%s' has uncommitted changes; commit or abandon them first" % name)
    if jj_has(path, '@ & ~empty() & ~description(exact:"")'):
        change = jj_log(path, "@", "change_id.shortest(8)")
        print("workspace '%s': its @ (%s) is a described change; running `jj new` so it lands as a commit" % (
            name, change))
        must(jj(path, "new"), "jj new")
    theirs = '"%s"@' % name
    unique = "parents(default@)..parents(%s)" % theirs
    conflicted = "conflicts() & (%s)" % unique
    landing = jj_ids(main, unique)
    if landing is None:  # not "nothing to land": that would go on to delete the workspace
        die(unreadable(main))
    if landing:
        base = jj_ids(main, "parents(default@)")
        if len(base) != 1:
            die("default's '@-' must be exactly one commit to land onto, got %d" % len(base))
        if jj_has(main, conflicted):
            die("workspace '%s' already has conflicts; resolve them in it first" % name)
        # Asked from `default`, so jj has snapshotted any uncommitted edits there first and this
        # operation holds them: both rebases below can be undone to it, edits included.
        before = out(jj(main, "op", "log", "--no-graph", "-n", "1", "-T", "id")) or die(unreadable(main))
        was_conflicted = jj_has(main, "conflicts() & @")
        if jj_has(main, "@ & ~empty()"):
            print("default has uncommitted changes; landing '%s' underneath them" % name)
        must(jj(main, "rebase", "-s", "roots(%s)" % unique, "-d", base[0]), "jj rebase")
        # A conflicted rebase is still a rebase to jj, and landing it would hide the conflict in `default`.
        if jj_has(main, conflicted):
            must(jj(main, "op", "restore", before), "jj op restore")
            die("landing '%s' on default's parent conflicts; rebase it in the workspace and resolve it there" % name)
        must(jj(main, "rebase", "-r", "@", "-d", "parents(%s)" % theirs), "jj rebase")
        # Carrying default's own edits on top is a rebase too, and can conflict with what landed.
        if not was_conflicted and jj_has(main, "conflicts() & @"):
            must(jj(main, "op", "restore", before), "jj op restore")
            die("landing '%s' conflicts with the uncommitted changes in default; commit them in default "
                "and rebase them over the landing, or rebase the workspace onto them, then land again" % name)
    # Only once the landing has held: a refused or undone one keeps the workspace, and its server.
    if session_isolated_to(path):
        # The harness keeps an isolated session bound to the directory it was isolated to, so after
        # this its every Bash call is refused as running in the shared checkout; only file tools stay.
        warn("this Claude Code session is isolated to workspace '%s'; removing it now means every Bash "
             "command in this session is refused from here on (only file tools and SendMessage keep "
             "working). Finish your shell work first, or land from another session." % name)
    stop_dev_servers(path)
    forget_and_discard(main, name, path)
    print("landed %d commit%s from '%s' on default; removed %s" % (
        len(landing), "" if len(landing) == 1 else "s", name, tilde(path)))
    print("default is at %s; cd there, since the directory you may be in is gone" % tilde(main))


def nudge():
    """SessionStart: one line to the user, only when there is something to say, and never a failure."""
    try:
        cwd = json.load(sys.stdin).get("cwd") or os.getcwd()
        found = finished_workspaces(cwd)
        if found:
            script = tilde(os.path.abspath(__file__))
            print(json.dumps({"systemMessage": "jj: %d finished workspace%s (%s) can be removed: %s prune" % (
                len(found), "" if len(found) == 1 else "s", ", ".join(f[0] for f in found), script)}))
    except Exception:  # a nudge must never cost anyone a session
        pass


def main(args):
    try:
        if not args:  # a WorktreeCreate / WorktreeRemove hook
            hook(json.load(sys.stdin))
        elif args[0] == "prune":
            prune(args[1:])
        elif args[0] == "land":
            land(args[1:])
        elif args[0] == "nudge":
            nudge()
        else:
            die("usage: worktree-hook.py [prune [--dry-run] [--yes] | land [<workspace>] | nudge]; with no arguments it "
                "is the worktree hook and reads its JSON on stdin")
    except Fail as e:
        print("error: %s" % e, file=sys.stderr)
        return 1
    except Exception as e:  # a malformed payload or a filesystem error: one message format for Claude
        print("error: unexpected %s: %s" % (type(e).__name__, e), file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
