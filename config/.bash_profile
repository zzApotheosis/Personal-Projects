#
# ~/.bash_profile
#

# Environment setup goes here
PATH="$HOME/.local/bin:$PATH"
PATH="$HOME/.cargo/bin:$PATH"
export PATH

# Source user-specific bashrc
[[ -f ~/.bashrc ]] && . ~/.bashrc

