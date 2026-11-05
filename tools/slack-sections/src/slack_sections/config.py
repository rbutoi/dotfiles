"""The TOML file: loading, validating, and finding it."""

import os
import sys
from dataclasses import dataclass
from pathlib import Path

import tomlkit
import tomlkit.exceptions
from tomlkit.items import AoT, Table

from .util import LEVELS, die, normalize_domain, normalize_emoji


CONFIG_DIR = Path(os.environ.get("XDG_CONFIG_HOME") or Path.home() / ".config") / "slack-sections"


@dataclass
class CfgSection:
    id: str | None
    name: str
    emoji: str
    notify: str | None  # the level for every channel in it, or None to leave theirs alone
    refs: list[str]
    table: Table


@dataclass
class Config:
    path: Path
    doc: tomlkit.TOMLDocument
    domain: str
    manage_order: bool
    sections: list[CfgSection]
    unsectioned: list[str] | None
    levels: dict[str, list[str]]  # level -> the refs its top-level list names
    leave: list[str]


def str_list(value: object, where: str) -> list[str]:
    if not isinstance(value, list) or not all(isinstance(v, str) for v in value):
        die(f"{where} must be a list of strings")
    return [str(v) for v in value]


def load_config(path: Path) -> Config:
    try:
        doc = tomlkit.parse(path.read_text())
    except tomlkit.exceptions.ParseError as e:
        die(f"{path}: {e}")
    except tomlkit.exceptions.TOMLKitError as e:  # e.g. a key given twice in one table
        die(f"{path}: {e}; check the table it names for a repeated key")
    data = doc.unwrap()
    known = {"workspace", "manage_order", *LEVELS, "leave", "unsectioned", "section"}
    if "unmuted" in data:
        die(f"{path}: `unmuted` is now `all_posts` (or `just_mentions`, to unmute to mentions only)")
    for key in set(data) - known:
        print(f"warning: {path}: unknown key {key!r} ignored", file=sys.stderr)
    if not isinstance(data.get("workspace"), str):
        die(f"{path}: `workspace` (e.g. \"myteam.slack.com\") is required")
    sections: list[CfgSection] = []
    aot = doc.get("section")
    for i, table in enumerate(aot if isinstance(aot, AoT) else []):
        t = table.unwrap()
        if not isinstance(t.get("name"), str) or not t["name"]:
            die(f"{path}: section #{i + 1} has no name")
        if "mute" in t:
            die(f"{path}: section {t['name']!r}: `mute` is now `notify`: one of {', '.join(map(repr, LEVELS))}")
        if t.get("notify", LEVELS[0]) not in LEVELS:
            die(f"{path}: section {t['name']!r}: notify must be one of {', '.join(map(repr, LEVELS))}")
        sections.append(
            CfgSection(
                id=t.get("id") or None,
                name=t["name"],
                emoji=normalize_emoji(str(t.get("emoji") or "")),
                notify=t.get("notify"),
                refs=str_list(t.get("channels", []), f"section {t['name']!r} channels"),
                table=table,
            )
        )
    cfg = Config(
        path=path,
        doc=doc,
        domain=normalize_domain(data["workspace"]),
        manage_order=bool(data.get("manage_order", False)),
        sections=sections,
        unsectioned=str_list(data["unsectioned"], "unsectioned") if "unsectioned" in data else None,
        levels={level: str_list(data.get(level, []), level) for level in LEVELS},
        leave=str_list(data.get("leave", []), "leave"),
    )
    validate(cfg)
    return cfg


def validate(cfg: Config) -> None:
    names = [s.name for s in cfg.sections]
    if dupes := {n for n in names if names.count(n) > 1}:
        die(f"{cfg.path}: duplicate section names: {', '.join(sorted(dupes))}")
    seen: dict[str, str] = {}
    places = [(f"section {s.name!r}", s.refs) for s in cfg.sections]
    places += [("unsectioned", cfg.unsectioned or []), ("leave", cfg.leave)]
    for where, refs in places:
        for ref in refs:
            key = normalize_ref(ref)
            if key in seen:
                die(f"{cfg.path}: {ref!r} is in both {seen[key]} and {where}")
            seen[key] = where
    listed: dict[str, str] = {}
    for level, refs in cfg.levels.items():
        for ref in refs:
            key = normalize_ref(ref)
            if key in listed:
                die(f"{cfg.path}: {ref!r} is in both {listed[key]} and {level}")
            listed[key] = level


def env_config_path() -> Path | None:
    env = os.environ.get("SLACK_SECTIONS_CONFIG")
    return Path(env).expanduser() if env else None


def default_config_path() -> Path:
    if env := env_config_path():
        return env
    found = sorted(CONFIG_DIR.glob("*.toml")) if CONFIG_DIR.is_dir() else []
    if len(found) == 1:
        return found[0]
    if not found:
        die(f"no config in {CONFIG_DIR}; pass --config, or run pull --workspace <domain> --config <path>")
    die(f"several configs in {CONFIG_DIR} ({', '.join(p.name for p in found)}); pass --config")


def normalize_ref(ref: str) -> str:
    return ref.strip().lstrip("#")
