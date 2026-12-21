# .bashrc

# Source global definitions
SYS_RC='/etc/bashrc'
if [ -f "${SYS_RC}" ]; then
    . "${SYS_RC}"
fi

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
