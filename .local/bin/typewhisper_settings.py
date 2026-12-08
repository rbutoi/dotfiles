#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.11"
# dependencies = []
# ///
"""Keep TypeWhisper's settings in the dotfiles repos: plan, apply, pull.

    typewhisper_settings.py plan    # what apply would change
    typewhisper_settings.py apply   # change TypeWhisper to match the files, after one yes
    typewhisper_settings.py pull    # record TypeWhisper's current state in the files, after one yes

STOPGAP: move the `defaults` part to Nix (nix-darwin `system.defaults.CustomUserPreferences` or Home
Manager), as ~/dev/infra already does for the local-inference hosts, once the dotfiles move there. Nix
cannot replace the rest: the dictionary, hotkeys, workflows, plugin list and model all live behind the
app's local API, not in a plist key. Keep that part, or drop it only if the app gains a declarative config.

Two files, both under ~/.config/typewhisper/ and linked there by `dot`:

  settings.toml  (dotfiles, public)  the engine and model to load, plus `defaults write` keys that the
                                     app's own backup does not carry (the API server switch)
  backup.json    (private-dots)      the app's own settings backup: dictionary, snippets, workflows,
                                     profiles, prompt actions, hotkeys, plugins and the preferences it
                                     chooses to export. It is private because the dictionary can hold
                                     names and work vocabulary.

The preferences plist is not tracked: macOS routes preferences through cfprefsd, which rewrites the file
atomically and so replaces a symlink with a regular file, and the plist is mostly noise (device IDs,
update timestamps, window frames). The app is driven through its own interfaces instead: the bundled
`typewhisper-cli` for the backup and for loading a model, `defaults` for the few keys outside the backup.

Limits worth knowing:
- `apply` imports with `--replace`, which overwrites workflows, profiles and prompt actions of the same
  name and replaces the hotkeys. Dictionary entries and snippets are only ever added: the app has no
  import that deletes them. A term removed from the file stays in the app until you delete it there, and
  `plan` lists those as "only in the app" so that `pull` can record the deletion.
- Models, API keys and licence are not in the backup. Only the engine and model in settings.toml are.
- The CLI talks to the app's local API server, so TypeWhisper must be running with Settings > Advanced >
  API Server on. The server answers 401 without a token (only /v1/status is open), yet the CLI needs no
  --api-token: the app writes api-discovery.json (mode 0600) beside its data in ~/Library/Application
  Support/TypeWhisper, which the CLI presumably reads. No token is stored here. Keep the token
  requirement on (`apiServerRequiresAuthentication`). When the server is off, `apply` still writes the `defaults`
  keys, which is how the switch gets set on a new machine; restart the app and run `apply` again.
"""

import argparse
import difflib
import json
import plistlib
import subprocess
import sys
import tempfile
import tomllib
from collections.abc import Callable
from pathlib import Path
from typing import NoReturn

CLI = "/Applications/TypeWhisper.app/Contents/MacOS/typewhisper-cli"
CONFIG_DIR = Path.home() / ".config" / "typewhisper"
SETTINGS = CONFIG_DIR / "settings.toml"
BACKUP = CONFIG_DIR / "backup.json"

# The sections of an export that are settings. A whitelist, so a field the app adds later (like
# `history`, `exportedAt` or `appVersion` today, which change without the settings changing) stays out
# of every diff until it is added here.
SECTIONS = ("dictionaryEntries", "hotkeys", "plugins", "preferences", "profiles", "promptActions",
            "schemaVersion", "snippets", "workflows")

# The app's import only adds these, never updates or deletes.
ADD_ONLY = ("dictionaryEntries", "snippets")

# `defaults write` type flag by exact Python type, since bool is an int.
DEFAULTS_FLAGS = {bool: "-bool", int: "-int", float: "-float", str: "-string"}


class CliError(Exception):
    pass


def die(msg: str) -> NoReturn:
    print(f"typewhisper_settings: {msg}", file=sys.stderr)
    sys.exit(1)


def cli(*args: str) -> str:
    try:
        r = subprocess.run([CLI, *args], capture_output=True, text=True)
    except FileNotFoundError:
        die(f"{CLI} not found; is TypeWhisper installed?")
    if r.returncode != 0:
        raise CliError(f"typewhisper {' '.join(args[:2])} failed: {(r.stderr or r.stdout).strip()}")
    return r.stdout


def normalize(backup: dict) -> dict:
    """The settings of an export, in a stable order, so two exports of the same settings diff clean."""
    out = {k: v for k, v in backup.items() if k in SECTIONS}
    # A plugin's version is only a label: reinstalling fetches the latest from the marketplace.
    out["plugins"] = sorted(({k: v for k, v in p.items() if k != "version"} for p in backup.get("plugins", [])),
                            key=lambda p: p.get("id", ""))
    # The app exports a hotkey's modifier key codes in a different order from one run to the next.
    out["hotkeys"] = {name: [{**h, "modifierKeyCodes": sorted(h.get("modifierKeyCodes", []))} for h in bindings]
                      for name, bindings in backup.get("hotkeys", {}).items()}
    out["dictionaryEntries"] = sorted(backup.get("dictionaryEntries", []),
                                      key=lambda e: (e.get("type", ""), e.get("original", ""), e.get("replacement", "")))
    return out


def dump(backup: dict) -> str:
    return json.dumps(backup, indent=2, sort_keys=True, ensure_ascii=False) + "\n"


def export() -> dict:
    """The app's export as is, history included (megabytes of dictation)."""
    with tempfile.NamedTemporaryFile(suffix=".json") as f:
        cli("export", f.name)
        # By name: the CLI replaces the file, so the open handle would still see the empty one.
        return json.loads(Path(f.name).read_text())


def import_backup(want: dict, live: dict) -> None:
    """Import `want`, which has only settings, in the shape the importer accepts.

    The importer rejects a backup without `history`, `exportedAt`, `appVersion` and a version on each
    plugin, so those come from the live export. A plugin the app does not have yet gets the label "0".
    """
    versions = {p["id"]: p["version"] for p in live.get("plugins", [])}
    plugins = [{"version": versions.get(p["id"], "0"), **p} for p in want.get("plugins", [])]
    full = {**want, "plugins": plugins, "history": [],
            "exportedAt": live["exportedAt"], "appVersion": live["appVersion"]}
    with tempfile.NamedTemporaryFile("w", suffix=".json") as f:
        f.write(dump(full))
        f.flush()
        cli("import", f.name, "--replace")


def udiff(old: str, new: str, old_name: str, new_name: str) -> list[str]:
    """Changed lines only, without the two header lines."""
    return list(difflib.unified_diff(old.splitlines(), new.splitlines(), old_name, new_name, lineterm="", n=0))[2:]


def describe(item: dict) -> str:
    arrow = f" -> {item['replacement']}" if item.get("replacement") else ""
    return f"{item.get('type', '?')}: {item.get('original', item.get('name', item.get('trigger', '?')))}{arrow}"


def defaults_values(domain: str) -> dict:
    """A domain's current values with their plist types, so a bool and an int stay distinct."""
    r = subprocess.run(["defaults", "export", domain, "-"], capture_output=True)
    return plistlib.loads(r.stdout) if r.returncode == 0 and r.stdout else {}


def write_default(domain: str, key: str, value: object) -> None:
    flag = DEFAULTS_FLAGS.get(type(value))
    if flag is None:
        die(f"settings.toml: {domain} {key}: only bool, int, float and string are supported")
    text = str(value).lower() if isinstance(value, bool) else str(value)
    subprocess.run(["defaults", "write", domain, key, flag, text], check=True)


class Plan:
    """What differs between the files and the running app.

    `lines` is everything to show; `actions` is only what apply has to do, `defaults` writes first.
    """

    def __init__(self) -> None:
        self.lines: list[str] = []
        self.actions: list[Callable[[], object]] = []
        settings = tomllib.loads(SETTINGS.read_text()) if SETTINGS.exists() else {}
        for domain, keys in settings.get("defaults", {}).items():
            self._defaults(domain, keys)
        try:
            if BACKUP.exists():
                self._backup(normalize(json.loads(BACKUP.read_text())), export())
            else:
                self.lines.append(f"backup: {BACKUP} does not exist yet; see pull")
            if "engine" in settings:
                self._engine(settings["engine"])
        except CliError as e:
            self.lines.append(f"  ! {e}\n    Is the API server on? Settings > Advanced > API Server")

    def _defaults(self, domain: str, keys: dict) -> None:
        current = defaults_values(domain)
        for key, value in keys.items():
            # Compared by exact type, so `1` does not satisfy `true`; apply converges it.
            if key not in current or type(current[key]) is not type(value) or current[key] != value:
                self.lines.append(f"  ~ defaults {domain} {key} -> {value}")
                self.actions.append(lambda d=domain, k=key, v=value: write_default(d, k, v))

    def _backup(self, want: dict, live: dict) -> None:
        have = normalize(live)
        changed = False
        for section in SECTIONS:
            w, h = want.get(section), have.get(section)
            if section in ADD_ONLY:
                to_add = [x for x in w or [] if x not in (h or [])]
                app_only = [x for x in h or [] if x not in (w or [])]
                self.lines += [f"  + {section} {describe(x)}" for x in to_add]
                self.lines += [f"  ? {section} only in the app (apply keeps it; pull records it) {describe(x)}"
                               for x in app_only]
                changed |= bool(to_add)
            elif w != h:
                changed = True
                self.lines.append(f"  ~ {section}")
                self.lines += [f"      {line}" for line in udiff(dump({section: h}), dump({section: w}), "app", "file")]
        if changed:
            self.actions.append(lambda: import_backup(want, live))

    def _engine(self, engine: dict) -> None:
        status = json.loads(cli("status", "--json"))
        if (status.get("engine"), status.get("model")) != (engine["id"], engine["model"]):
            self.lines.append(f"  ~ engine {status.get('engine')}/{status.get('model')} -> {engine['id']}/{engine['model']}")
            self.actions.append(lambda: cli("models", "load", "--engine", engine["id"], "--model", engine["model"]))


def confirm(prompt: str) -> bool:
    if not sys.stdin.isatty():
        die("needs a terminal to ask for confirmation")
    try:
        return input(f"{prompt} [y/N] ").strip().lower() in ("y", "yes")
    except EOFError:
        return False


def cmd_plan() -> None:
    print("\n".join(Plan().lines) or "TypeWhisper already matches the files.")


def cmd_apply() -> None:
    plan = Plan()
    print("\n".join(plan.lines) or "TypeWhisper already matches the files.")
    if not plan.actions:
        return
    if not confirm("Apply?"):
        die("not applied")
    try:
        for action in plan.actions:
            action()
    except CliError as e:
        die(str(e))
    print("applied")


def cmd_pull() -> None:
    if not BACKUP.exists():
        die(f"{BACKUP} does not exist. Create an empty backup.json in private-dots' .config/typewhisper/, "
            "run `dot update`, then pull; writing it here would leave an untracked file.")
    try:
        new = dump(normalize(export()))
    except CliError as e:
        die(str(e))
    old = BACKUP.read_text()
    if new == old:
        print("backup.json already matches TypeWhisper.")
        return
    diff = udiff(old, new, "backup.json", "app")
    print("\n".join(diff[:80]))
    if len(diff) > 80:
        print(f"... {len(diff) - 80} more lines")
    if not confirm(f"Write {BACKUP}?"):
        die("not written")
    # Write in place: a rename onto the path would replace the dot symlink with a regular file.
    BACKUP.write_text(new)
    print(f"wrote {BACKUP}")


def main() -> None:
    parser = argparse.ArgumentParser(description="Keep TypeWhisper's settings in the dotfiles repos.", epilog=__doc__,
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = parser.add_subparsers(dest="cmd", required=True)
    sub.add_parser("plan", help="show what apply would change").set_defaults(fn=cmd_plan)
    sub.add_parser("apply", help="change TypeWhisper to match the files").set_defaults(fn=cmd_apply)
    sub.add_parser("pull", help="update backup.json from TypeWhisper").set_defaults(fn=cmd_pull)
    try:
        parser.parse_args().fn()
    except KeyboardInterrupt:
        die("interrupted")


if __name__ == "__main__":
    main()
