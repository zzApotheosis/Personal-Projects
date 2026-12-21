#
# ~/.bash_profile
#

# Environment setup goes here
PATH="$HOME/.local/bin:$PATH"
PATH="$HOME/.cargo/bin:$PATH"
export PATH

# GnuPG TTY
export GPG_TTY=$(tty)

# Declare Preferred Editor
export EDITOR="emacs"

# Source user-specific bashrc
[[ -f ~/.bashrc ]] && . ~/.bashrc

