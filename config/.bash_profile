#
# ~/.bash_profile
#

# Environment setup goes here
if ! [[ "$PATH" =~ "$HOME/.local/bin" ]]; then
    PATH="$HOME/.local/bin:$PATH"
fi
if ! [[ "$PATH" =~ "$HOME/.cargo/bin:" ]]; then
    PATH="$HOME/.cargo/bin:$PATH"
fi
export PATH


[[ -f ~/.bashrc ]] && . ~/.bashrc

