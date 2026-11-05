"""One workspace through a fresh pull, edits, apply, Slack-side drift, conflicts and deletes."""

import re

from slack_sections.apply import cmd_apply
from slack_sections.config import load_config
from slack_sections.plan import make_plan
from slack_sections.pull import cmd_pull
from slack_sections.slack import fetch_live
from slack_sections.snapshot import load_base


def test_round_trip(env):
    fake, answers, cfg_path = env.fake, env.answers, env.cfg_path
    # fresh pull
    answers[:] = ["y"]
    cmd_pull(cfg_path, "myteam")
    assert answers == []

    # plan right after pull: nothing to do
    cmd_apply(load_config(cfg_path), dry_run=True)

    # edit the file: new section, notify policy, move, rename, leave, drop Misc, order
    text = cfg_path.read_text()
    text = text.replace("manage_order = false", "manage_order = true")
    text = text.replace('leave = []', 'leave = ["triage-old"]')
    text = text.replace('name = "Platform"', 'name = "Platform: mine"  # renamed')
    # drop the Misc section entirely, add a Bots section at the top
    start = text.index('[[section]]\nid = "Lmisc"')
    text = text[:start].rstrip() + "\n"
    text = text.replace("[[section]]\nid = \"Lplat\"", '''# my bots
[[section]]
name = "Bots"
emoji = ":robot_face:"
notify = "muted"
channels = ["alerts", "feed", "random"]

[[section]]
id = "Lplat"''', 1)
    # take alerts/random/feed out of unsectioned since they're listed in Bots now
    text = re.sub(r'unsectioned = \[[^\]]*\]', 'unsectioned = []', text, flags=re.S)
    cfg_path.write_text(text)
    print(text)

    # plan
    cmd_apply(load_config(cfg_path), dry_run=True)

    # apply: one yes covers the whole plan
    cfg = load_config(cfg_path)
    plan = make_plan(cfg, fetch_live(fake), load_base(cfg.domain))
    assert all(c.rows for c in plan.changes)
    answers[:] = ["y"]
    cmd_apply(cfg, dry_run=False)
    print("fake order:", fake.order(), "assign:", fake.assignment(), "muted:", fake.muted)
    assert fake.order() == ["Bots", "Platform: mine"], fake.order()
    assert fake.assignment()["C0BOTS0001"] == "Bots" and fake.assignment()["C0RAND0001"] == "Bots"
    assert fake.muted == {"C0FEED0001", "C0BOTS0001", "C0RAND0001"}
    assert "C0OLD00001" not in fake.convs
    assert answers == []

    # plan again: nothing left
    cfg = load_config(cfg_path)
    plan = make_plan(cfg, fetch_live(fake), load_base(cfg.domain))
    print([c.summary for c in plan.changes])
    assert plan.changes == [], plan.changes

    # Slack-side drift: move help-platform back out in the client, mute platform
    fake.sec("Lplat")["ch"].remove("C0HELP0001")
    fake.muted.add("C0PLAT0001")
    plan = make_plan(cfg, fetch_live(fake), load_base(cfg.domain))
    print("drift:", plan.drift)
    assert len(plan.drift) == 1 and plan.changes == []

    # pull adopts the drift (and new section id)
    answers[:] = ["y"]
    cmd_pull(cfg_path, None)
    cfg = load_config(cfg_path)
    print(cfg_path.read_text())
    assert "help-platform" in (cfg.unsectioned or [])
    assert "platform" in cfg.levels["muted"]
    assert next(s for s in cfg.sections if s.name == "Bots").id == "Lnew1"
    assert "# my bots" in cfg_path.read_text() and "# renamed" in cfg_path.read_text()

    # conflict: file and Slack both move alerts
    text = cfg_path.read_text().replace('["alerts", "feed", "random"]', '["feed", "random"]')
    text = text.replace('unsectioned = [', 'unsectioned = [\n    "alerts",', 1)
    cfg_path.write_text(text)
    fake.sec("Lnew1")["ch"].remove("C0BOTS0001")
    fake.sec("Lplat")["ch"].append("C0BOTS0001")
    answers[:] = ["n"]
    cmd_pull(cfg_path, None)
    plan = make_plan(load_config(cfg_path), fetch_live(fake), load_base("myteam.slack.com"))
    print([c.summary for c in plan.changes])
    assert any(c.kind == "move" and c.cids == ["C0BOTS0001"] for c in plan.changes)

    # removing a channel from `muted` unmutes it
    text = cfg_path.read_text().replace('    "platform",\n', '', 1)
    cfg_path.write_text(text)
    plan = make_plan(load_config(cfg_path), fetch_live(fake), load_base("myteam.slack.com"))
    print([c.summary for c in plan.changes])
    assert any(c.kind == "notify" and c.level == "all_posts" and c.cids == ["C0PLAT0001"] for c in plan.changes)

    # deleting a section from the file deletes it; declining keeps it pending
    text = cfg_path.read_text()
    start = text.index("# my bots")
    end = text.index("[[section]]\nid = \"Lplat\"")
    cfg_path.write_text(text[:start] + text[end:])
    cfg = load_config(cfg_path)
    plan = make_plan(cfg, fetch_live(fake), load_base(cfg.domain))
    print([c.summary for c in plan.changes])
    assert any(c.kind == "delete" for c in plan.changes)
    answers[:] = ["n"]
    cmd_apply(cfg, dry_run=False)
    plan = make_plan(cfg, fetch_live(fake), load_base(cfg.domain))
    assert any(c.kind == "delete" for c in plan.changes)
    hist = list((env.state_dir / "history" / "myteam.slack.com").glob("*.json"))
    assert hist, "no snapshot history"
