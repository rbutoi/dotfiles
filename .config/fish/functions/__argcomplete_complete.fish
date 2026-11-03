function __argcomplete_complete --description 'Complete a script through argcomplete; $argv[1] is the command'
    # argcomplete's own `register-python-argcomplete --shell fish` output, minus the
    # per-command copy: the protocol is env vars in, candidates back on fd 8, so one
    # function serves every script. The script re-runs itself up to its
    # `argcomplete.autocomplete(parser)` call, prints the candidates, and exits.
    # Registered for each opted-in script by conf.d/argcomplete.fish.
    set -lx _ARGCOMPLETE 1
    set -lx _ARGCOMPLETE_DFS \t
    set -lx _ARGCOMPLETE_IFS \n
    set -lx _ARGCOMPLETE_SUPPRESS_SPACE 1
    set -lx _ARGCOMPLETE_SHELL fish
    set -lx COMP_LINE (commandline -p)
    set -lx COMP_POINT (string length (commandline -cp))
    set -lx COMP_TYPE
    # Candidates come back on fd 8, so stdout and stderr are dropped. Debug: run with
    # `1>&9` in place of `1>/dev/null` to see what the script printed.
    $argv[1] 8>&1 9>&2 1>/dev/null 2>&1
end
