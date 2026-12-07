status is-interactive; or return

# Tab completion for every ~/.local/bin script that opts in. A script opts in with
# three things, none of which needs a completion file kept in sync with its flags:
#   - a `# PYTHON_ARGCOMPLETE_OK` comment near the top (this is what is grepped for),
#   - `argcomplete` in its PEP 723 dependencies,
#   - `argcomplete.autocomplete(parser)` before `parse_args()`, behind an
#     `"_ARGCOMPLETE" in os.environ` check so normal runs never import it.
# Candidates and descriptions then come from the script's real argparse parser.
# One grep at startup, no per-script file reads; a new script is picked up by the
# next shell. `command` skips fish's grep wrapper, which runs an extra grep first.
for script in (command grep -l PYTHON_ARGCOMPLETE_OK ~/.local/bin/*.py 2>/dev/null)
    set -l cmd (path basename $script)
    complete --command $cmd -f -a "(__argcomplete_complete $cmd)"
end
