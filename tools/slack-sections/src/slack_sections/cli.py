"""Argument parsing and dispatch to the commands."""

import argparse
from pathlib import Path

import slack_sections

from .apply import cmd_apply
from .config import CONFIG_DIR, default_config_path, env_config_path, load_config
from .login import cmd_login
from .pull import cmd_pull
from .slack import SlackError
from .util import die, normalize_domain


def main() -> None:
    parser = argparse.ArgumentParser(prog="slack_sections.py", description=(slack_sections.__doc__ or "").split("\n\n")[1],
                                     formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("--config", type=Path, help=f"default: the only *.toml in {CONFIG_DIR}, or $SLACK_SECTIONS_CONFIG")
    sub = parser.add_subparsers(dest="cmd", required=True)
    login = sub.add_parser("login", help="store a session token and cookie in the Keychain")
    login.add_argument("workspace", nargs="?", help="e.g. myteam (default: the config's workspace)")
    pull = sub.add_parser("pull", help="update the file from Slack, asking before writing it")
    pull.add_argument("--workspace", help="needed only when creating the file")
    sub.add_parser("plan", help="show what apply would change")
    sub.add_parser("apply", help="change Slack to match the file, after one yes to the whole plan")
    args = parser.parse_args()

    try:
        if args.cmd == "login":
            domain = normalize_domain(args.workspace) if args.workspace else load_config(
                args.config or default_config_path()).domain
            cmd_login(domain)
        elif args.cmd == "pull":
            path = args.config or env_config_path()
            if path is None and args.workspace:
                path = CONFIG_DIR / f"{normalize_domain(args.workspace).split('.')[0]}.toml"
            cmd_pull(path or default_config_path(), args.workspace)
        else:
            cmd_apply(load_config(args.config or default_config_path()), dry_run=args.cmd == "plan")
    except SlackError as e:
        hint = "; the session expired, run login again" if e.error in ("invalid_auth", "not_authed") else ""
        die(f"{e}{hint}")
    except KeyboardInterrupt:
        die("interrupted")
