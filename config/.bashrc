# .bashrc

# Append a directory to PATH only if it exists and isn't already present
path_append() {
    local dir="$1"
    [[ -d "$dir" ]] || return 0
    case ":$PATH:" in
        *":$dir:"*) ;;                 # already present
        *) PATH="${PATH:+$PATH:}$dir" ;;
    esac
}

# Optional: same idea for prepending (higher priority)
path_prepend() {
    local dir="$1"
    [[ -d "$dir" ]] || return 0
    case ":$PATH:" in
        *":$dir:"*) ;;
        *) PATH="$dir${PATH:+:$PATH}" ;;
    esac
}

# Source global definitions
SYS_RC='/etc/bashrc'
if [ -f "${SYS_RC}" ]; then
    . "${SYS_RC}"
fi
SYS_RC='/etc/bash.bashrc'
if [ -f "${SYS_RC}" ]; then
    . "${SYS_RC}"
fi

# Environment setup
path_prepend "${HOME}/.local/bin"
path_prepend "${HOME}/.cargo/bin"
export GPG_TTY=$(tty)
export EDITOR="emacs"

# If this is an interactive shell, let's jump straight into Nushell
if [[ $- == *i* ]] && ! shopt -q login_shell && command -v nu >/dev/null 2>&1; then
    exec nu
fi

# User specific aliases and functions
if [ -d ~/.bashrc.d ]; then
    for rc in ~/.bashrc.d/*; do
        if [ -f "$rc" ]; then
            . "$rc"
        fi
    done
fi
unset rc

# Custom aliases
alias c='clear'
alias ls='ls --color=auto'
alias l='ls -lah'
