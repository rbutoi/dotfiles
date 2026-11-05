"""The three notification levels of Slack's "Notify you about..." menu, both directions."""

from slack_sections.apply import cmd_apply
from slack_sections.config import load_config
from slack_sections.pull import cmd_pull

from .test_regressions import edit, plan_for, synced


def test_pull_writes_just_mentions_set_in_slack_and_plan_then_has_nothing(env):
    synced(env)
    edit(env, "just_mentions = []\n", "")  # a file from before levels has no such key
    env.fake.desktop["C0PLAT0001"] = "mentions_dms"  # picked Just mentions in the app
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    text = env.cfg_path.read_text()
    assert text.index("just_mentions") < text.index("[[section]]")  # a top-level key, not the last section's
    assert load_config(env.cfg_path).levels["just_mentions"] == ["platform"]
    assert plan_for(env).changes == []


def test_a_section_set_to_just_mentions_writes_desktop_and_mobile(env):
    synced(env)
    edit(env, 'id = "Lplat"\nname = "Platform"\nemoji = "star"\n', 'id = "Lplat"\nname = "Platform"\nemoji = "star"\nnotify = "just_mentions"\n')
    plan = plan_for(env)
    rows = sorted(r for c in plan.changes if c.kind == "notify" for r in c.rows)
    assert rows == [("#help-platform", "all new posts", "just mentions"), ("#platform", "all new posts", "just mentions")]
    env.answers[:] = ["y"]
    cmd_apply(load_config(env.cfg_path), dry_run=False)
    assert env.fake.desktop == {"C0HELP0001": "mentions_dms", "C0PLAT0001": "mentions_dms"}
    assert plan_for(env).changes == []


def test_unmuting_to_just_mentions_and_back_to_the_default(env):
    synced(env)  # feed is muted in Slack, so the fresh file lists it under `muted`
    edit(env, 'muted = [\n    "feed",\n]', 'muted = []')
    edit(env, "just_mentions = []", 'just_mentions = ["feed"]')
    env.answers[:] = ["y"]
    cmd_apply(load_config(env.cfg_path), dry_run=False)
    assert "C0FEED0001" not in env.fake.muted and env.fake.desktop["C0FEED0001"] == "mentions_dms"

    edit(env, 'just_mentions = ["feed"]', "just_mentions = []")  # out of every list: back to all new posts
    rows = [r for c in plan_for(env).changes for r in c.rows]
    assert rows == [("#feed", "just mentions", "all new posts")]
