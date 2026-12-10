export PATH=/home/plucky/:/home/linuxbrew/.linuxbrew/share:/home/plucky/.rbenv/shims/ruby:/Users/plucky/.pyenv/shims/:/Users/plucky/.rbenv/shims:/home/linuxbrew/.linuxbrew/bin/cargo:/Users/plucky/.local/bin:/Users/plucky/.pyenv/versions/3.13.6/bin/:/home/linuxbrew/.linuxbrew/bin/:/home/linuxbrew/.linuxbrew/sbin/:/usr/local/sbin:/usr/local/bin:/usr/sbin:/usr/bin:/bin:/sbin/:/snap/bin/:/home/plucky/.cargo/bin/:/home/.local/bin/:/home/plucky/.local/bin/uv/:/home/linuxbrew/.linuxbrew/Cellar/tree-sitter/:/home/linuxbrew/.linuxbrew/lib/ruby/gems/4.0.0/bin:/home/linuxbrew/.linuxbrew/Cellar/python@3.14/3.14.6/bin/:/home/plucky/pix/build/meson-private/cmake_gtk+-3.0

if command -v pyenv 1>/dev/null 2>&1; then
    eval "$(pyenv init - zsh)"
                   fi

export PATH="/home/plucky/.pyenv/shims/python:$PATH"

ZINIT_HOME="${XDG_DATA_HOME:-${HOME}/.local/share}/zinit/zinit.git"

if [ ! -d "$ZINIT_HOME" ]; then
    mkdir -p "$(dirname $ZINIT_HOME)"
    git clone https://github.com/zdharma-continuum/zinit.git "$ZINIT_HOME"
fi

source "${ZINIT_HOME}/zinit.zsh"

# zinit ice depth=1; zinit light romkatv/powerlevel10k

zinit light zsh-users/zsh-syntax-highlighting
zinit light zsh-users/zsh-completions
zinit light zsh-users/zsh-autosuggestions
zinit light Aloxaf/fzf-tab

autoload -U compinit && compinit

zinit cdreplay -q

# To customize prompt, run `p10k configure` or edit ~/.p10k.zsh.
# [[ ! -f ~/.p10k.zsh ]] || source ~/.p10k.zsh

bindkey -e
bindkey '^p' history-search-backward
bindkey '^n' history-search-forward

HISTSIZE=1000
HISTFILE=~/.zsh_history
SAVEHIST=$HISTSIZE
HISTDUP=erase

setopt appendhistory
setopt sharehistory
setopt hist_ignore_space
setopt hist_ignore_all_dups
setopt hist_save_no_dups
setopt hist_ignore_dups
setopt hist_find_no_dups

zstyle ':completion:*' matcher-list 'm:{a-z}={A-Za-z}'
zstyle ':completion:*' list-colors "${(s.:.)LS_COLORS}"
zstyle ':completion:*' menu no
zstyle ':fzf-tab:complete:cd:*' fzf-preview 'ls --color $realpath'
zstyle ':fzf-tab:complete:__zoxide_z:*' fzf-preview 'ls --color $realpath'


# alias ec="emacsclient -t --socket-name=/run/user/1000/emacs/server"
alias emacs=/opt/homebrew/Cellar/emacs/31.1_1/bin/emacs
alias lb='cd ..'
alias lg='colorls --gs'
alias lt='colorls --tree'
alias lz='eza -la --time=modified --color=always --icons=always'
alias ly='eza -lha --color=always --icons=always --group-directories-first'
alias lx='eza -la --time=modified --color=always --icons=always --group-directories-first'
alias myip="curl http://ipecho.net/plain; echo"
alias bu='emacs -q -l ~/project/Prot/init.el &'
alias ec='/opt/homebrew/Cellar/emacs/31.1_1/bin/emacsclient -n $1'
alias ez="emacsclient --create-frame $1"
alias ff='du -a ~/project/ 2>/dev/null | grep -i $1'

# pyenv config
export PYENV_ROOT="$HOME/.pyenv"
if command -v pyenv 1>/dev/null 2>&1; then
  eval "$(pyenv init -)"
fi

FPATH=~/.rbenv/completions:"$FPATH"

# Turn off all beeps
unsetopt BEEP
# Turn off autocomplete beeps
# unsetopt LIST_BEEP

test -e "${HOME}/.iterm2_shell_integration.zsh" && source "${HOME}/.iterm2_shell_integration.zsh"

function y() {
	local tmp="$(mktemp -t "yazi-cwd.XXXXXX")" cwd
	yazi "$@" --cwd-file="$tmp"
	IFS= read -r -d '' cwd < "$tmp"
	[ -n "$cwd" ] && [ "$cwd" != "$PWD" ] && builtin cd -- "$cwd"
	rm -f -- "$tmp"
}

if [[ -n $GHOSTTY_RESOURCES_DIR ]]; then
 source "$GHOSTTY_RESOURCES_DIR"/shell-integration/zsh/ghostty-integration
fi

# Shell Integration.
eval "$(fzf --zsh)"
eval "$(zoxide init --cmd cd zsh)"

# UV virtual environment
export UV_DEFAULT_VENV="$HOME/.venv"
if [ -z "$VIRTUAL_ENV" ]; then  # Only activate if no venv is currently active
    if [ ! -d "$HOME/.venv/$UV_DEFAULT_VENV" ]; then
        uv venv "$HOME/.venv/$UV_DEFAULT_VENV"
    fi
#   source "$HOME/.venv/$UV_DEFAULT_VENV/bin/activate"
fi

# Make UV the default pip installer
alias pip="uv pip"

# Deactivate any existing venv before activating a new one
function activate() {
    if [ -n "$VIRTUAL_ENV" ]; then
        deactivate
    fi
    source "$1/bin/activate"
}

. "$HOME/.local/bin/env"

# echo xmodmap ~/.Xmodmap >> ~/.zshrc
 
eval "$(starship init zsh)"
