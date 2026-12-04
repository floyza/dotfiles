{
  config,
  lib,
  pkgs,
  ...
}:

{
  programs.zsh = {
    enable = true;
    dotDir = config.home.homeDirectory;
    autosuggestion.enable = true;
    enableCompletion = true;
    syntaxHighlighting.enable = true;
    defaultKeymap = "emacs";
    plugins = (
      with pkgs;
      [
        {
          name = "zsh-powerlevel10k";
          src = zsh-powerlevel10k;
          file = "share/zsh-powerlevel10k/powerlevel10k.zsh-theme";
        }
        {
          name = "zsh-history-substring-search";
          src = zsh-history-substring-search;
          file = "share/zsh-history-substring-search/zsh-history-substring-search.zsh";
        }
      ]
    );
    # so it runs before compinit
    initContent = lib.mkMerge [
      # p10k instant prompt must come first in .zshrc
      (lib.mkOrder 200 ''
        if [[ -r "''${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-''${(%):-%n}.zsh" ]]; then
          source "''${XDG_CACHE_HOME:-$HOME/.cache}/p10k-instant-prompt-''${(%):-%n}.zsh"
        fi
      '')
      (lib.mkOrder 550 ''
        fpath=(~/bin/.zsh-completions $fpath)
      '')
      ''
        export EDITOR=vim # a workaround for broken home.sessionVariables
        if [[ "$INSIDE_EMACS" = 'vterm' ]] \
           && [[ -n "$EMACS_VTERM_PATH" ]] \
              && [[ -f "$EMACS_VTERM_PATH"/etc/emacs-vterm-zsh.sh ]]; then
                 source "$EMACS_VTERM_PATH"/etc/emacs-vterm-zsh.sh
        fi
        weather () {
                curl https://wttr.in/"$1"
        }
        idot () {
                dot -Tpng $*
        }
        nr () {
                nix run "nixpkgs#$1" "''${@:2}"
        }
        nsh () {
                nix shell --impure --expr "with (import <nixpkgs> {}); $*"
        }
        ni () {
                nix flake init -t "my#$1"
        }
        nn () {
                nix flake new $1 -t "my#$1"
        }
        nbp () {
                nix build --impure --expr "with (import <nixpkgs> {}); $*"
        }
        bindkey -M emacs '^P' history-substring-search-up
        bindkey -M emacs '^N' history-substring-search-down
        #setopt extendedglob

        function osc7-pwd() {
            emulate -L zsh # also sets localoptions for us
            setopt extendedglob
            local LC_ALL=C
            printf '\e]7;file://%s%s\e\' $HOST ''${PWD//(#m)([^@-Za-z&-;_~])/%\''${(l:2::0:)$(([##16]#MATCH))}}
            }

        function chpwd-osc7-pwd() {
            (( ZSH_SUBSHELL )) || osc7-pwd
        }
        add-zsh-hook -Uz chpwd chpwd-osc7-pwd

        source ${./p10k.zsh}
      ''
    ];
    shellAliases = {
      octal = "stat -c '%a %n'";
      cp = "cp --reflink=auto";
      ec = "emacs -nw";
      ns = "nix search nixpkgs";
      cat = "bat -p";
      #sway = "sway -Dnoscanout"; I think this was for VRR, and fixed?
    };
    shellGlobalAliases = {
      G = "| grep -i";
    };
  };
}
