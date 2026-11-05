"""
Slack Sections
==============
Manage a Slack sidebar (custom sections, which channel sits in which section,
how each one notifies you, which to leave) as a TOML file, and keep the file and
Slack converging on each other.

    slack_sections.py login myteam          # store a session token + cookie in the Keychain
    slack_sections.py pull                  # Slack -> TOML (shows the file diff, asks before writing)
    slack_sections.py plan                  # TOML -> Slack, printed only
    slack_sections.py apply                 # TOML -> Slack, after one yes to the whole plan

`apply` prints every change as a before -> after table, grouped by what kind of
change it is (sections, moves, notification levels, leaves, deletes) with a count for each,
and changes nothing in Slack without a single yes to all of it. One question
over a table you can read, rather than a question per change: a run of prompts
trains you to answer `y` without reading, which is how a whole sidebar gets
muted by accident. `apply` refuses to run without a terminal to ask on.

The APIs
--------
Sections and muting have no public API. This uses the internal methods Slack's
own web client calls, which only answer a browser *session*: an `xoxc-` token
plus the `d` cookie it is bound to. Everything else (listing conversations,
leaving) is the public Web API, which accepts the same session.

    users.channelSections.list                    sections, their order, their channels
    users.channelSections.create                  name, emoji, [next_channel_section_id]
    users.channelSections.set                     channel_section_id, name, emoji, [next_...]
    users.channelSections.delete                  channel_section_id
    users.channelSections.channels.bulkUpdate     insert / remove: JSON [{channel_section_id, channel_ids}]
    users.prefs.get                               prefs.all_notifications_prefs (a JSON string)
    users.prefs.setNotifications                  name=muted|desktop|mobile, value, global=false, channel_id
    users.conversations, conversations.leave      public

Quirks that shape the code, as observed by other clients of these endpoints
(tammersaleh/slack-cli, Yannicked/NoSlacking, jacobwgillespie/slack-inbox):

  - `set` clears any key it is not sent, so name and emoji always travel together.
  - `create` answers invalid_arguments without an `emoji` key; an empty one is fine.
  - Emoji are bare names (`robot_face`), never `:robot_face:`. One wrapping pair of
    colons is stripped from the config so either spelling works.
  - Writes answer `{"ok": true}` whether or not anything changed, and `list` can lag
    a write. So `apply` re-reads Slack afterwards, retrying for a few seconds, and
    reports what has not shown up yet rather than trusting the write.
  - `list` paginates by cursor and has been seen returning the same sections with a
    fresh cursor forever; pages stop when one brings nothing new.
  - `bulkUpdate` refuses to insert into a built-in section (Channels, Direct
    messages, External connections, ...) with cannot_modify_special_sections,
    though a `remove` sent in the same call still takes effect.
    Those sections hold whatever no custom section claims, so moving a channel
    back to one is only a `remove` from the custom section holding it.
  - Section ordering via `next_channel_section_id` (a section sits directly above
    the one it names) is how the web client drags sections; nobody documents it,
    so `manage_order` is off unless the config turns it on, and the post-apply
    re-read is what says whether it took.

Credentials
-----------
The token and cookie together are the whole browser session: anything holding
them can act as you in that workspace, DMs included. They live only in the login
Keychain (service "slack-sections", accounts "<domain>:token" / "<domain>:cookie"),
are entered at `security`'s own hidden prompt so they never pass through argv or
shell history, and are never written to disk or printed. SLACK_SECTIONS_TOKEN and
SLACK_SECTIONS_COOKIE override the Keychain for a single run.

To find them, open https://app.slack.com/client in a browser signed in to the
workspace, then in devtools:

    token:   Console ->
             Object.values(JSON.parse(localStorage.localConfig_v2).teams)
                   .map(t => [t.domain, t.token])
             and take the xoxc- token for the workspace's domain
    cookie:  Application -> Cookies -> https://app.slack.com -> `d` (starts xoxd-).
             Devtools shows it %-escaped, and it must go out that way: its
             base64 `+`, `/` and `=` would otherwise be misread by Slack.
             Either form works here, because connect() re-escapes it, which
             also covers devtools' "show URL-decoded" checkbox being on.

A session token expires when Slack signs the browser session out; `invalid_auth`
means run `login` again.

TLS goes through `truststore`, i.e. the macOS keychain's trust settings, because
uv's bundled Python does not trust the corporate TLS-inspection root and fails
every request with CERTIFICATE_VERIFY_FAILED.

The file
--------
    workspace = "myteam.slack.com"
    manage_order = false     # true: [[section]] order is the sidebar order
    # Notification levels, by the names of Slack's "Notify you about..." menu.
    # These lists win over a section's `notify`.
    all_posts = []                      # All new posts
    just_mentions = ["team-cocotaa"]    # Just mentions
    muted = ["github-status"]           # Mute and hide
    leave = ["triage-old-incident"]
    unsectioned = ["random"]     # Slack's built-in Channels section

    [[section]]
    id = "L0123ABCD"         # written by `pull`; leave it out for a new section
    name = "Bots and alerts"
    emoji = "robot_face"
    notify = "muted"         # optional: the level for all of these (all_posts, just_mentions, muted)
    channels = ["github-status", "C0B1USRTYKV"]

Channels are named without `#`, or by ID (which survives a rename and is the
only handle a DM has). A channel may appear in one place only.

What the file manages, and what it leaves alone:

  - Sections are matched to Slack by `id`, then by exact name. One with neither is
    created. A section Slack has that the file never listed is left alone; one the
    file *did* list at the last sync and no longer does is deleted (its channels fall
    back to Channels). Renaming is editing `name` under a kept `id`.
  - A channel listed under a section is moved there. A channel Slack has in a section
    the file manages, but which the file no longer lists anywhere, goes back to
    Channels. Channels in unmanaged sections stay put.
  - A notification level is managed only where the file says something: one of
    the three level lists, or the `notify` of the section the file lists it in. A
    channel with neither keeps whatever level it has, with one exception: taking a
    channel out of a level list puts it back on the workspace default (your global
    notification setting), rather than leaving it where the list put it with nothing
    in the file saying so. `pull` lists only the channels whose level differs from
    that default; the rest follow it.
  - Slack stores the level as the channel's `desktop` and `mobile` prefs
    (`everything` for All new posts, `mentions_dms` for Just mentions), with Mute
    and hide as a separate `muted` pref on top, so unmuting returns a channel to
    the level it had. A channel with no level of its own follows the global one.
  - `leave` leaves channels you are in. Leaving is the one change you cannot undo
    from here (a private channel needs a re-invite), so the table shows it in
    capitals, and a channel listed there is never moved or re-leveled on the way out.
  - A channel shared with another organization (Slack Connect) always sits in
    Slack's External connections section, so its owner can tell at a glance
    that people outside the company read it. The file cannot place one in a
    section, and one found in a section the file manages is moved back. Its
    notification level is managed like any other channel's.

Eventual consistency
--------------------
Both directions run against a snapshot of Slack as it stood at the last
successful pull or apply, kept in ${XDG_STATE_HOME:-~/.local/state}/slack-sections/<domain>.json.
Each sync moves the previous one to history/<domain>/<when it was taken>.json
beside it (the last 100 are kept), so what the sidebar looked like before a run,
notification levels included, stays on record after the run.
That snapshot is what turns "the file and Slack disagree" into "who moved":

                         file == snapshot          file != snapshot
    Slack == snapshot    in sync                   you edited the file: apply pushes it
    Slack != snapshot    Slack changed: pull       both changed: a conflict; pull keeps
                         adopts it, apply leaves   the file's side and says so, apply
                         it alone (drift)          pushes the file's side

So `apply` never silently reverts something done in the Slack client since the
last sync (it reports it as drift and points at `pull`), and `pull` never
overwrites an edit you have not applied yet. Declining a change at the prompt
leaves the file ahead of Slack, and the next `apply` offers it again. Run
either in any order, as often as you like: each pass moves the two closer and
neither undoes the other's work.

A channel the snapshot never saw (one joined since the last sync) has no
Slack-side change to conflict with, so where the file puts it counts as an edit.

Without a snapshot (the first run), there is nothing to tell the sides apart:
`apply` treats every difference as an edit to push, and `pull` treats every
difference as Slack's, after asking whether to overwrite the file.

`pull` rewrites the file in place with tomlkit, so comments and key order in it
survive. A channel list it changes is rewritten whole, which drops comments
*inside* that one array; existing entries keep their order and new ones are
appended. It writes through a symlink to the real file (this lives in a dotfiles
repo), not over the link.

Layout
------
A uv project (`tools/slack-sections` in the dotfiles repo, which `.dotignore`
keeps out of $HOME). `slack` is the API client and reading the sidebar, `config`
the file, `snapshot` the last sync and its history, `resolve` names to IDs,
`plan` the desired state and the before -> after table, `apply` and `pull` the
two directions, `login` the Keychain, and `cli` the arguments. Tests run against
an in-memory Slack in `tests/` (`uv run pytest`). `~/.local/bin/slack_sections.py`
is a launcher that runs the project, so the command keeps its name.
"""
