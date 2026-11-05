"""Storing a session token and cookie in the Keychain."""

import getpass
import urllib.parse

import slack_sections

from .slack import connect, keychain_set
from .util import die


def cmd_login(domain: str) -> None:
    print((slack_sections.__doc__ or "").split("To find them,")[1].split("A session token expires")[0].rstrip())
    for account, what, prefix in ((f"{domain}:token", "xoxc- token", "xoxc-"),
                                  (f"{domain}:cookie", "d cookie (xoxd-...)", "xoxd-")):
        secret = getpass.getpass(f"\n{what} for {domain} (input is hidden): ").strip()
        if account.endswith(":cookie"):
            secret = urllib.parse.quote(urllib.parse.unquote(secret), safe="")
        if not secret.startswith(prefix):
            die(f"that does not start with {prefix}")
        keychain_set(account, secret)
        print(f"stored ({len(secret)} characters)")
    who = connect(domain).call("auth.test")
    print(f"\nsigned in as {who.get('user')} on {who.get('team')} ({who.get('url')})")
