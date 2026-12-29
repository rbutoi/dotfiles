# pure shows user@host only when SSH_CONNECTION is set. koh is a remote shell too, but it only
# sets TERM on its pty; the Studio's koh-shell wrapper (infra nix/iroh-gateway.nix) exports
# KOH_CONNECTION=1 rather than faking SSH_CONNECTION. Defining this in conf.d wins over pure's
# autoloaded function, so both kinds of remote shell render the same segment.
function _pure_prompt_ssh --description 'Print user@host for SSH and koh sessions'
    if test "$SSH_CONNECTION" != ""; or test "$KOH_CONNECTION" = 1
        echo "$pure_symbol_ssh_prefix"(_pure_user_at_host)
    end
end
