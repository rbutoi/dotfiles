# -*- sh-basic-offset:2 -*-
#
# PATH setup for bash, including the non-interactive bash that Claude Code's
# Bash tool runs (CLAUDE_CODE_SHELL in the Claude settings). The tool sources
# ~/.bashrc, and .bashrc sources this file before its interactive guard.
#
# fish is the shell for people (.config/fish/). bash is the shell for agents,
# because it is the shell that most models know best. Keep this file boring:
# no aliases, no functions that shadow standard commands, no output, no network.

# fish's mise hook rewrites PATH on each prompt, but only in the interactive
# fish that started this process tree. The shims resolve the right tool version
# on each call instead, so non-interactive shells see mise-managed tools too.
case ":$PATH:" in
  *":$HOME/.local/share/mise/shims:"*) ;;
  *) PATH="$HOME/.local/share/mise/shims:$PATH" ;;
esac

# my own scripts
case ":$PATH:" in
  *":$HOME/.local/bin:"*) ;;
  *) PATH="$HOME/.local/bin:$PATH" ;;
esac

export PATH
