"""Cases the three-way merge once got wrong, each from a fresh pull."""

from slack_sections.apply import cmd_apply
from slack_sections.config import load_config
from slack_sections.plan import make_plan
from slack_sections.pull import cmd_pull
from slack_sections.slack import fetch_live
from slack_sections.snapshot import load_base


def synced(env):
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, "myteam")
    assert env.answers == []


def plan_for(env):
    cfg = load_config(env.cfg_path)
    return make_plan(cfg, fetch_live(env.fake), load_base(cfg.domain))


def edit(env, old, new):
    text = env.cfg_path.read_text()
    assert old in text, old
    env.cfg_path.write_text(text.replace(old, new, 1))


def test_channel_joined_since_the_sync_is_an_edit_not_a_conflict(env, capsys):
    synced(env)
    env.fake.convs["C0NEW00001"] = "fresh"
    edit(env, 'channels = [\n    "help-platform",', 'channels = [\n    "fresh",\n    "help-platform",')
    plan = plan_for(env)
    assert plan.drift == []
    assert any(c.kind == "move" and "C0NEW00001" in c.cids for c in plan.changes)
    capsys.readouterr()
    env.answers[:] = ["n"]
    cmd_pull(env.cfg_path, None)
    assert "conflict" not in capsys.readouterr().out


def test_a_channel_being_left_is_not_moved_or_re_leveled_first(env):
    synced(env)
    edit(env, '    "random",\n', "")
    edit(env, "leave = []", 'leave = ["random"]')
    edit(env, "muted = [", 'muted = [\n    "random",')
    plan = plan_for(env)
    assert [c.kind for c in plan.changes if "C0RAND0001" in c.cids] == ["leave"]


def test_a_section_deleted_in_slack_sets_no_levels(env):
    synced(env)
    edit(env, 'id = "Lmisc"\nname = "Misc"\nemoji = ""\n', 'id = "Lmisc"\nname = "Misc"\nemoji = ""\nnotify = "muted"\n')
    env.fake.sections.remove(env.fake.sec("Lmisc"))  # deleted in Slack; random falls back to Channels
    plan = plan_for(env)
    assert not any(c.kind == "notify" and "C0RAND0001" in c.cids for c in plan.changes)


def test_an_external_channel_goes_back_to_external_connections(env):
    synced(env)
    env.fake.convs["C0EXT00001"] = "partner-shared"
    env.fake.ext.add("C0EXT00001")
    env.fake.sec("Lplat")["ch"].append("C0EXT00001")
    rows = [r for c in plan_for(env).changes if c.kind == "move" for r in c.rows if r[0] == "#partner-shared"]
    assert rows == [("#partner-shared", "Platform", "External connections")]

    edit(env, 'channels = [\n    "help-platform",', 'channels = [\n    "partner-shared",\n    "help-platform",')
    assert any("partner-shared" in w and "External connections" in w for w in plan_for(env).warnings)
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    assert "partner-shared" not in env.cfg_path.read_text()


def test_pull_adopts_a_reorder_and_rename_made_in_slack(env):
    synced(env)
    edit(env, "manage_order = false", "manage_order = true")
    fake = env.fake
    misc = fake.sec("Lmisc")
    fake.sections.remove(misc)
    fake.sections.insert(fake.sections.index(fake.sec("Lplat")), misc)  # Misc dragged above Platform
    fake.sec("Lplat")["name"] = "Platform (renamed in Slack)"
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    text = env.cfg_path.read_text()
    assert text.index('name = "Misc"') < text.index('name = "Platform (renamed in Slack)"')
    assert plan_for(env).changes == []


def test_a_new_section_does_not_undo_a_reorder_made_in_slack(env):
    synced(env)
    edit(env, "manage_order = false", "manage_order = true")
    edit(env, '[[section]]\nid = "Lmisc"', '[[section]]\nname = "New"\nemoji = ""\nchannels = []\n\n[[section]]\nid = "Lmisc"')
    fake = env.fake
    misc = fake.sec("Lmisc")
    fake.sections.remove(misc)
    fake.sections.insert(fake.sections.index(fake.sec("Lplat")), misc)  # Misc dragged above Platform

    orders = [c.order for c in plan_for(env).changes if c.kind == "order"]
    assert orders == [["Lmisc", "Lplat", "new:New"]]  # Slack's order kept; New placed after Platform, as in the file

    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    text = env.cfg_path.read_text()
    assert text.index('name = "Misc"') < text.index('name = "Platform"') < text.index('name = "New"')


def test_a_slack_reorder_left_alone_by_apply_is_still_pulled_afterwards(env):
    synced(env)
    edit(env, "manage_order = false", "manage_order = true")
    fake = env.fake
    misc = fake.sec("Lmisc")
    fake.sections.remove(misc)
    fake.sections.insert(fake.sections.index(fake.sec("Lplat")), misc)  # Misc dragged above Platform
    edit(env, 'name = "Platform"', 'name = "Platform: mine"')  # and an unrelated edit in the file

    env.answers[:] = ["y"]
    cmd_apply(load_config(env.cfg_path), dry_run=False)
    assert fake.order() == ["Misc", "Platform: mine"]  # apply kept Slack's order

    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    text = env.cfg_path.read_text()
    assert text.index('name = "Misc"') < text.index('name = "Platform: mine"')
    assert plan_for(env).changes == []


def test_pull_adopts_a_reorder_alongside_a_section_new_to_the_file(env):
    synced(env)
    edit(env, "manage_order = false", "manage_order = true")
    fake = env.fake
    misc = fake.sec("Lmisc")
    fake.sections.remove(misc)
    fake.sections.insert(fake.sections.index(fake.sec("Lplat")), misc)  # Misc dragged above Platform
    fake.sections.insert(0, dict(id="Lnewer", name="Made in Slack", emoji="", type="standard", ch=[]))
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    text = env.cfg_path.read_text()
    assert text.index('name = "Made in Slack"') < text.index('name = "Misc"') < text.index('name = "Platform"')
    assert plan_for(env).changes == []


def test_a_reorder_keeps_each_section_its_own_comment(env):
    synced(env)
    edit(env, "manage_order = false", "manage_order = true")
    edit(env, '[[section]]\nid = "Lplat"', '# About Platform.\n[[section]]\nid = "Lplat"')
    edit(env, '[[section]]\nid = "Lmisc"', '# About Misc.\n[[section]]\nid = "Lmisc"')
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)  # record the comments' file in the snapshot's sync
    unchanged = env.cfg_path.read_text()
    fake = env.fake
    misc = fake.sec("Lmisc")
    fake.sections.remove(misc)
    fake.sections.insert(fake.sections.index(fake.sec("Lplat")), misc)
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)
    text = env.cfg_path.read_text()
    assert '# About Misc.\n[[section]]\nid = "Lmisc"' in text
    assert '# About Platform.\n[[section]]\nid = "Lplat"' in text
    assert text.index("Lmisc") < text.index("Lplat")
    assert "\n\n\n" not in text
    assert unchanged.count("# About") == text.count("# About") == 2


def test_pull_adding_an_id_keeps_every_comment(env):
    synced(env)
    edit(env, '[[section]]\nid = "Lplat"',
         '# About New.\n[[section]]\nname = "New"\n# between keys\nemoji = ""\nchannels = []\n\n# About Platform.\n[[section]]\nid = "Lplat"')
    env.answers[:] = ["y"]
    cmd_apply(load_config(env.cfg_path), dry_run=False)  # creates New in Slack
    env.answers[:] = ["y"]
    cmd_pull(env.cfg_path, None)  # writes New's id
    text = env.cfg_path.read_text()
    assert '# About New.\n[[section]]\nid = "Lnew1"\nname = "New"\n# between keys\n' in text
    assert '# About Platform.\n[[section]]\nid = "Lplat"' in text
