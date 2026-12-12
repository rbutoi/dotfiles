# Philosophy

These dotfiles are meant to outlive the tools they configure. Terminals, multiplexers,
window managers and AI providers change every year or two; what stays is a set of habits.
No single tool, company or person should become load-bearing, and staying independent
should cost as little extra work as it can.

## Habits are the stable layer; tools are replaceable

The keys in my hands matter more than the program reading them: the `ctrl+j` prefix,
Emacs movement keys everywhere (shell, copy mode, editor), fish as the shell. A new tool
is configured to fit those habits, not the other way round, so its config starts by
porting the prefix bindings. That is what keeps a move between terminals or window
managers cheap.

Configs share one vocabulary: prefix, tab, pane, session, copy mode, resurrection. A
config's comments describe what a binding or setting does in those terms, and never by
reference to the tool it replaced, so each file reads on its own and nothing goes stale
when the old tool is gone. Naming another tool is fine when a setting is about working
with it, such as an outer terminal's terminfo name. [KEYS.md](KEYS.md) lists the shared
bindings.

## Prefer open source with independent governance

Pick tools that are open source and that no single company or person controls. A good
proprietary or venture-funded tool is fine to use, but not to depend on; the same goes for
an open project tied closely to one person or one company's product line, however good
the work. A closed-source terminal built on a library governed by that company's founder
is what made this explicit.

## Keep the exit working, and small

Next to anything I depend on but don't control, keep an open alternative that works
today, so that leaving takes an afternoon, not a weekend. Its config is real but minimal:
the basic workflows first, and everything else written down as commented-out candidates
beside the code it would join, enabled when it is actually missed. A port that tries to
reproduce every feature up front is never finished, and rots before it is used.

Independence is not an excuse for a pile of half-configs. An alternative is checked and
committed like anything else, and a retired tool is left dormant rather than
half-maintained (see "Live vs. dormant" in [AGENTS.md](../AGENTS.md)).

## Own the thin layer, not the stack

Maintain my own version of things small enough to maintain alone, and use upstream for
everything else.

- **Worth owning:** the fork of `dotfiler` that links these files, and short scripts that
  turn an app's settings into a text file.
- **Not worth owning:** a fork of a terminal, a multiplexer or an editor. Configure them,
  report bugs upstream, and switch if they go somewhere I don't want to follow.

The test is whether the extra piece would survive me not touching it for six months.
That is also why settings shared between tools are kept in step by hand against one
table, not generated from it: a generator needs a translator for every tool's syntax, and
a build step in a repo that is otherwise the live config.

## Providers are configuration, not architecture

Endpoints, models and keys for AI providers are written once and read by every client, so
switching provider means editing a value, not rewriting a workflow.

## Plain text, with the reasons

Every setting lives in a text file in git, with comments that say why it is set (see
"Comments carry the reasoning" in [AGENTS.md](../AGENTS.md)). Moving to a new tool then means
reading the reasons and carrying over the ones that still apply, instead of
reverse-engineering a config file.
