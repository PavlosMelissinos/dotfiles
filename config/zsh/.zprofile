export XDG_CONFIG_HOME="$HOME/.config"
export XDG_CACHE_HOME="$HOME/.cache"
export XDG_DATA_HOME="$HOME/.local/share"
export XDG_STATE_HOME="$HOME/.local/state"
export XDG_DATA_DIRS=$HOME/.nix-profile/share:$HOME/.share:"${XDG_DATA_DIRS:-/usr/local/share/:/usr/share/}"

# Per-app XDG relocation vars live in home/session.nix (home.sessionVariables),
# see ADR-0018. Only shell-specific bits stay here.
export DOCKER_CONFIG="$XDG_CONFIG_HOME"/docker
export TMUX_HOME="$XDG_CONFIG_HOME/tmux" # used by oh-my-tmux
zstyle ':completion:*' cache-path $XDG_CACHE_HOME/zsh/zcompcache

# PATH management now handled by home-manager sessionVariables
# PyEnv path initialization moved to home-manager
#export PATH="$PATH:$HOME/.poetry/bin"
#export PATH="$PATH:$CARGO_HOME/bin"

#now
#screenfetch

if [ -z $DISPLAY ] && [ "$(tty)" = "/dev/tty2" ]; then
   exec sway
fi
export XDG_DATA_DIRS="$HOME/.local/share:$XDG_DATA_DIRS"
