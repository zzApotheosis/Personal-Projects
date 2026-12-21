# .bashrc

# Source global definitions
SYS_RC='/etc/bashrc'
if [ -f "${SYS_RC}" ]; then
    . "${SYS_RC}"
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
