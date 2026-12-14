if [ -d /Users/adam/go/bin ]; then
  export PATH=/Users/adam/go/bin:$PATH
fi

if [ -f ~/.nix-profile/etc/profile.d/nix.sh ]; then
  source ~/.nix-profile/etc/profile.d/nix.sh
fi

if [ -f ~/.dotfiles/bash/functions ]; then
  source ~/.dotfiles/bash/functions
fi

if [ -f ~/.dotfiles/bash/aliases ]; then
  source ~/.dotfiles/bash/aliases
fi

if [ -d ~/.nix-profile/share/zsh/site-functions ]; then
  fpath=(~/.nix-profile/share/zsh/site-functions $fpath)
fi

enable_auto_completes() {
  eval "$(fzf --zsh)"
  if command -v tailscale &> /dev/null; then
    source <(tailscale completion zsh)
  fi
}

# Fix for TRAMP
[[ $TERM == "dumb" ]] && unsetopt zle && PS1='$ ' && return
#http://stackoverflow.com/a/12575883/2344737
autoload -Uz promptinit && promptinit
autoload -Uz compinit && compinit
#https://wiki.archlinux.org/index.php/zsh#Prompts
autoload -Uz colors && colors

if [ -n "$INSIDE_EMACS" ]; then
  export TERM=xterm-256color
fi

#http://zsh.sourceforge.net/Doc/Release/Options.html
#https://martinheinz.dev/blog/110
SAVEHIST=10000000
HISTSIZE=10000000
HISTFILE=~/.zsh_history
setopt INC_APPEND_HISTORY
setopt SHARE_HISTORY
setopt HIST_IGNORE_DUPS
setopt HIST_IGNORE_ALL_DUPS
setopt EXTENDED_HISTORY
setopt HIST_SAVE_NO_DUPS
setopt HIST_EXPIRE_DUPS_FIRST
setopt HIST_FIND_NO_DUPS
setopt correctall

if [ -f ~/.bash_profile ]; then
  source ~/.bash_profile
fi

precmd() {
  gitStatus="$(git symbolic-ref --short -q HEAD 2> /dev/null)"
  k8sInfo="$(get_k8s_info)"
  NEWLINE=$'\n'
  PROMPT="%~ %{$fg[yellow]%}${gitStatus}%{$reset_color%} "
  PROMPT+="$fg[cyan]%}${k8sInfo}%{$reset_color%}"
  PROMPT+="${NEWLINE}%D{%I:%M}%{$fg[magenta]%}❯ %{$reset_color%}"
}

if [ -f ~/.dotfiles/zsh/plugins/ht.plugin.zsh ]; then
  source ~/.dotfiles/zsh/plugins/ht.plugin.zsh
fi

export EDITOR='vim '

# Use C-x C-e to edit the current command line
# http://nuclearsquid.com/writings/edit-long-commands/
autoload -U edit-command-line
zle -N edit-command-line
bindkey '\C-x\C-e' edit-command-line

#http://superuser.com/questions/417627/oh-my-zsh-history-completion
bindkey '\e[A' history-beginning-search-backward
bindkey '\e[B' history-beginning-search-forward

export PATH="$HOME/.yarn/bin:$PATH"

export PATH="$HOME/bin:$PATH"

autoload -U +X bashcompinit && bashcompinit
complete -o nospace -C /usr/local/bin/terraform terraform

select_cluster() {
    local clusters=$(kubectl config get-contexts -o name)
    echo "$clusters" | fzf --height 40% --border --prompt="Select cluster: " --layout=reverse
}

insert_cluster() {
    local selected=$(select_cluster)
    if [ -n "$selected" ]; then
        LBUFFER+="$selected"
    fi
    zle redisplay
}

zle -N insert_cluster
bindkey '^k' insert_cluster

# Optional helper for command substitution
get_cluster() {
    select_cluster
}

# Function to get current k8s context and namespace
function get_k8s_info() {
  # First check if kubectl is in PATH
  if command -v kubectl &> /dev/null; then
    KUBECTL="kubectl"
  else
    return
  fi

  CONTEXT=$($KUBECTL config current-context 2>/dev/null)
  if [[ $? -eq 0 ]]; then
    NAMESPACE=$($KUBECTL config view --minify --output 'jsonpath={..namespace}' 2>/dev/null)
    if [[ -z "$NAMESPACE" ]]; then
      NAMESPACE="default"
    fi
    echo "$CONTEXT:$NAMESPACE"
  fi
}

if command -v direnv &> /dev/null; then
  export DIRENV_LOG_FORMAT="$(printf "\033[2mdirenv: %%s\033[0m")"
  eval "$(direnv hook zsh)"
fi

_direnv_hook() {
  (( ${+compstate} )) && return 0
  eval "$(direnv export zsh 2> >(egrep -v -e '^....direnv: export' >&2))"
}
export NIXPKGS_ALLOW_UNFREE=1

enable_auto_completes

ulimit -S -n 10000

if [ -e /Users/adam/.nix-profile/etc/profile.d/nix.sh ]; then . /Users/adam/.nix-profile/etc/profile.d/nix.sh; fi # added by Nix installer

# C-g: pick a commit with fzf and insert its SHA at the cursor.
# On an empty line, fill in the whole reset-author rebase instead.
insert_git_sha() {
    local sha=$(git log --oneline --decorate --color=always 2>/dev/null |
        fzf --ansi --no-sort --height 40% --border --layout=reverse --prompt="Select commit: " \
            --preview 'git show --stat --color=always {1}' | awk '{print $1}')
    if [ -n "$sha" ]; then
        if [ -z "$BUFFER" ]; then
            BUFFER="git rebase $sha --exec 'git commit --amend --no-edit --reset-author'"
            CURSOR=$#BUFFER
        else
            LBUFFER+="$sha"
        fi
    fi
    zle reset-prompt
}

zle -N insert_git_sha
bindkey '^g' insert_git_sha
