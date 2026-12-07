function __mise_activate_cached --description 'Source `mise activate fish` from a cache'
    # `mise activate fish` prints the same script for the same mise binary, settings
    # and PATH, so a new shell can skip that launch and run mise only for hook-env:
    # each launch can stall ~270ms while the endpoint scanner vets it. Terminals start
    # fish with different PATHs, so there is one file per key, kept as its first line
    # (fish has no builtin hash). update_cached_confs.fish can't build this ahead of
    # time: the script embeds the PATH it was run with.
    set -l bin (path resolve (command -s mise))
    set -l key "# $bin "(path mtime $bin ~/.config/mise/config.toml | string join ' ')" $PATH"
    set -l dir ~/.cache/fish/mise-activate
    for file in $dir/*.fish
        read -l first <$file
        if test "$first" = "$key"
            source $file
            return
        end
    end

    mkdir -p $dir
    # Copies for an old mise or PATH would otherwise pile up; a pruned one in use is
    # simply written again.
    command find $dir -name '*.fish' -mtime +30 -delete
    begin
        echo $key
        command mise activate fish
    end >$dir/$fish_pid.tmp
    mv $dir/$fish_pid.tmp $dir/$fish_pid.fish # whole file at once: other new shells may read it
    source $dir/$fish_pid.fish
end
