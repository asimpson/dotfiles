{ pkgs, ... }:
let
  fetchRev = import ../fetch-revision.nix { inherit pkgs; };
  mob = import ../local-packages/mob.nix;
  gen-env = import ../local-packages/gen-env.nix;
  drag-share = import ../local-packages/drag-share.nix;
  new-meet = import ../local-packages/new-meet.nix;
  merge-github-notifs = import ../local-packages/merge-github-notifs.nix;
  win-switch-rs = import ../local-packages/win-switch-rs.nix { inherit pkgs; };

in {
  environment.systemPackages = with pkgs; [
    vim
    zip
    unzip
    bash
    firefox
    ffmpeg-full
    mpv
    slack
    rofi
    google-chrome
    mpd
    desktop-file-utils
    flameshot
    git
    hack-font
    docker
    pavucontrol
    hunspell
    hunspellDicts.en_US-large
    obs-studio
    clipster
    dunst
    mpc
    solaar
    jq
    nautilus
    polkit_gnome
    qemu_kvm
    qemu
    virt-manager
    ripgrep
    xclip
    tailscale
    remmina
    direnv
    spice-gtk
    fzf
    fd
    docker-compose
    peek
    mob
    gen-env
    drag-share
    iwgtk
    gh
    merge-github-notifs
    llm
    getmail6
    age
    neovim
    nerd-fonts.symbols-only
    notmuch
    openssl
    rofimoji
    win-switch-rs
    virt-viewer
    kubectl
    ncmpcpp
    plexamp
    difftastic
    new-meet
    zed-editor
    delve
    opencode
    ((pkgs.emacsPackagesFor pkgs.emacs).emacsWithPackages (epkgs: [
      epkgs.treesit-grammars.with-all-grammars
      epkgs.vterm
    ]))
    hicolor-icon-theme
    lua-language-server
    snixembed
  ];
}
