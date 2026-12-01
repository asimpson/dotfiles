{
  modulesPath,
  lib,
  pkgs,
  ...
}:

let
  zshrc = builtins.readFile "/home/adam/.zshrc";
  npmPrefix = "/home/agent/.npm-global";
  home = "/home/agent";
  piExt = /home/adam/.dotfiles/pi-extensions;
  extensionPath = "${home}/.pi/agent/extensions";
  md = builtins.readFile ./AGENTS.md;
  gcxToken = builtins.readFile ./gcx.token;
  agents = pkgs.writeText "AGENTS.md" md;
  claude = pkgs.writeText "CLAUDE.md" md;
  sendPatchSrc = builtins.readFile ./sendPatch.sh;
  sendPatch = pkgs.writeShellScriptBin "sendPatch" sendPatchSrc;
  unstable = import (builtins.fetchTarball "https://channels.nixos.org/nixos-unstable/nixexprs.tar.xz") {
    config.allowUnfreePredicate = pkg: lib.getName pkg == "amp-cli";
    system = pkgs.stdenv.hostPlatform.system;
  };
  amp = unstable.amp-cli;
  piMailReceiver = pkgs.stdenv.mkDerivation {
    pname = "pi-mail-receiver";
    version = "0.1.0";
    src = /home/adam/Projects/pi-mail-receiver;
    nativeBuildInputs = [ pkgs.go ];
    buildPhase = ''
      runHook preBuild
      export HOME=$TMPDIR
      export GOCACHE=$TMPDIR/go-cache
      export GOPATH=$TMPDIR/go
      go build -trimpath -ldflags "-s -w" -o pi-mail-receiver .
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      install -Dm755 pi-mail-receiver $out/bin/pi-mail-receiver
      runHook postInstall
    '';
  };
  slackcli = pkgs.buildGoModule {
    pname = "slackcli";
    version = "d6d803c";
    src = builtins.fetchGit {
      url = "git@github.com:grafana/slackcli.git";
      rev = "d6d803c941a8404c8d9b499fd2e59047fe844207";
    };
    vendorHash = "sha256-olJYlWOn+8z2Nvja0bmD9/46icQ5zK3aLPOaREK8RZM=";
    env.CGO_ENABLED = 0;
    ldflags = [
      "-s"
      "-w"
      "-X main.version=d6d803c"
    ];
  };
  npmGlobals = [
    "@anthropic-ai/claude-code"
    "@openai/codex"
    "@earendil-works/pi-coding-agent"
  ];
in
{
  imports = [
    "${modulesPath}/profiles/minimal.nix"
    "${modulesPath}/profiles/qemu-guest.nix"
  ];

  networking = {
    hostName = "llm-jail";
    #set a hosts entry for a specific IP in libvirt
    useDHCP = true;
    firewall = {
      enable = false;
    };
  };

  #ssh-keygen -t ed25519 -f vm-host-key -N ""
  environment.etc."ssh/ssh_host_ed25519_key" = {
    source = ./ssh/vm-host-key;
    mode = "0600";
  };
  environment.etc."ssh/ssh_host_ed25519_key.pub" = {
    source = ./ssh/vm-host-key.pub;
    mode = "0644";
  };

  services.openssh = {
    enable = true;
    settings = {
      KbdInteractiveAuthentication = false;
      PasswordAuthentication = false;
      PermitRootLogin = "no";
      X11Forwarding = false;
    };
    hostKeys = [
      {
        path = "/etc/ssh/ssh_host_ed25519_key";
        type = "ed25519";
      }
    ];
  };

  programs.zsh.enable = true;
  programs.git = {
    enable = true;
    config = {
      user.name = "agent";
      user.email = "agent@llm-jail";
    };
  };

  services.qemuGuest.enable = true;

  services.tailscale = {
    enable = true;
    interfaceName = "userspace-networking";
  };

  users.mutableUsers = false;
  users.users.agent = {
    isNormalUser = true;
    description = "Sandbox operator";
    extraGroups = [
      "wheel"
      "docker"
    ];
    shell = pkgs.zsh;
    linger = true;
    openssh.authorizedKeys.keys = [
      "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABgQDJPyPjtPWFcMjjaeW3ts3nfBOYRHnZkyGhgcOUr/gvGv/z1xb2KyrfXgpTIfWU7b5ZHNoS28c/s7gqMAlylROe/N4dYQXeORxuuTO473fdveuUgRoHAu6NlMzKWuELI9KwOyASQibQt9GS0M41bVHHg33JxQhyM5jbif06ynW8qSsT8h7xM+wvq3YD+4IDZcIPOKn4AlRxOc5FHauJMaLwQMMk6RcFKUcxOUDdqMwC2xb5t1OKEM/2A686OopXZY21QuYJoWBrXLxFVpfCdf+2/6+2CnFDaxwv+oLbrZRnsJglIGhMN4T8gj4AnyKniIUMMMHFkwDyLbmjxzrhFNU5MTSKUtx1k4b6+Z2hkMgkf3biyZW1rafxZ4B/6TJxFPxWzF4ayTdf+Yu27n4Z5kx44jiojfDaUSTp0mg3w2Gf1ozcwW4KHMjGPtIUs3U71ZtFsxliZMY5/7osRAwt/kwuLGx9YqWz+bmoPUEcp9YHukw+Pv3hUPxNKVIA42E+J+0= adam@nix-grafana"
    ];
  };

  security.sudo.wheelNeedsPassword = false;

  environment.systemPackages = with pkgs; [
    bashInteractive
    curl
    git
    htop
    btop
    jq
    ripgrep
    rsync
    vim
    nodejs
    gh
    fzf
    bat
    sendPatch
    piMailReceiver
    gcx
    amp
    slackcli
  ];

  system.activationScripts.gcx = {
    deps = [ ];
    text = ''
      mkdir -p ${home}/.config/gcx
      cat > ${home}/.config/gcx/config.yaml <<'EOF'
      contexts:
        default: {}
        ops-ops:
          grafana:
            server: https://ops.grafana-ops.net/
            token: ${gcxToken}
            auth-method: token
          cloud:
            stack: ops-ops
      current-context: ops-ops
      EOF
    '';
  };

  system.activationScripts.npmsetup = {
    deps = [ ];
    text = ''
      cat > ${home}/.npmrc <<'EOF'
      prefix=${npmPrefix}
      EOF

      cat > ${home}/.zshrc <<'EOF'
      ${zshrc}
      HISTFILE=/persist/zsh/history
      export PATH="$PATH:${npmPrefix}/bin"
      alias claude="claude --dangerously-skip-permissions "
      alias codex="codex --dangerously-bypass-approvals-and-sandbox "
      alias piro="pi --tools read,grep,find,ls"
      precmd() {
        PROMPT="%~ %{$fg[yellow]%}=jail=%{$reset_color%} "
        PROMPT+="%D{%I:%M}%{$fg[magenta]%}❯ %{$reset_color%}"
      }
      EOF

      chown agent:users ${home}/.npmrc
    '';
  };

  system.activationScripts.tokenSetup = {
    deps = [ ];
    text = ''
      mkdir -p ${home}/.ro-tokens
      ln -sf /persist/gh_token ${home}/.ro-tokens/gf-token
      ln -sf /persist/personal_token ${home}/.ro-tokens/personal-token
    '';
  };

  system.activationScripts.agentMarkdown = {
    deps = [ ];
    text = ''
      install -Dm644 ${agents} ${home}/.codex/AGENTS.md
      install -Dm644 ${claude} ${home}/.claude/CLAUDE.md
      install -Dm644 ${agents} ${home}/.pi/agent/AGENTS.md
    '';
  };

  system.activationScripts.extensions = {
    deps = [ ];
    text = ''
      install -d ${extensionPath}
      cp -R ${piExt}/. ${extensionPath}/
      rm -rf ${extensionPath}/gondolin
      chown -R agent:users ${extensionPath}
    '';
  };

  systemd.services.agent-npm-globals = {
    description = "Install various harness";
    wantedBy = [ "multi-user.target" ];
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    path = [ pkgs.nodejs ];

    serviceConfig = {
      Type = "oneshot";
      User = "agent";
      Group = "users";
      WorkingDirectory = home;
      Restart = "on-failure";
      RestartSec = "10s";
      Environment = [
        "HOME=${home}"
        "NPM_CONFIG_PREFIX=${npmPrefix}"
        "PATH=${npmPrefix}/bin:/run/current-system/sw/bin"
      ];
    };

    script = "npm install -g ${lib.escapeShellArgs npmGlobals}";
  };

  systemd.user.services.amp = {
    description = "Amp remote runner";
    wantedBy = [ "default.target" ];
    unitConfig.ConditionUser = "agent";
    environment.HOME = home;
    path = [
      npmPrefix
      "/run/current-system/sw"
    ];
    serviceConfig = {
      ExecStart = "${amp}/bin/amp --no-tui --runner-id llmjail --discover-dirs";
      Restart = "always";
      RestartSec = "5s";
    };
  };

  systemd.services.pi-mail-receiver = {
    description = "Receive reply mail and enqueue prompts into pi sessions";
    wantedBy = [ "multi-user.target" ];
    wants = [
      "network-online.target"
      "agent-npm-globals.service"
    ];
    after = [
      "network-online.target"
      "agent-npm-globals.service"
    ];

    serviceConfig = {
      Type = "simple";
      User = "agent";
      Group = "users";
      WorkingDirectory = home;
      Restart = "always";
      RestartSec = "5s";
      ExecStart =
        "${piMailReceiver}/bin/pi-mail-receiver"
        + " --listen 0.0.0.0:2525"
        + " --session-root ${home}/.pi/agent/sessions"
        + " --pi-bin ${npmPrefix}/bin/pi"
        + " --hash-length 48"
        + " --routing-prefix patches+";
      Environment = [
        "HOME=${home}"
        "PATH=${npmPrefix}/bin:/run/current-system/sw/bin"
      ];
    };
  };

  virtualisation = {
    docker = {
      enable = true;
      autoPrune.enable = true;
    };
  };

  # created an disk on the host: qemu-img create -f qcow2 ~/llm-jail-persist 1G
  # mounted that into the vm via virtual machine manager
  # in the VM: mkfs.ext4 -L persist /dev/vdb
  fileSystems."/persist" = {
    device = "/dev/disk/by-label/persist";
    fsType = "ext4";
    neededForBoot = true;
  };

  systemd.tmpfiles.rules = [
    "L+ ${home}/.codex - - - - /persist/.codex"
    "L+ ${home}/.claude - - - - /persist/.claude"
    "L+ ${home}/.claude.json - - - - /persist/.claude.json"
    "L+ ${home}/.pi - - - - /persist/.pi"
    "L+ ${home}/.config - - - - /persist/.config"
    "d /mnt - - - -"
  ];

  system.stateVersion = "25.11";
}
