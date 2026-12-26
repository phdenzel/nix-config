{
  pkgs,
  lib,
  config,
  inputs,
  ...
}: let
  ifTheyExist = groups: builtins.filter (group: builtins.hasAttr group config.users.groups) groups;
  userName = "phdenzel";
  hostName = "ygdrasil";
in {
  imports = [
    inputs.sops-nix.nixosModules.sops
    ../_common/sops.nix
    inputs.home-manager.nixosModules.home-manager
  ];

  sops-user = {
    enable = true;
    user = "${userName}";
    host = "${hostName}";
    sshKeys = ["id_ed25519" "gh_id_ed25519" "iso_id_ed25519"];
    gpgKeys = ["pwds"];
    genericKeys = [
      "syncthing/${userName}/${hostName}/password"
      "syncthing/${userName}/${hostName}/cert.pem"
      "syncthing/${userName}/${hostName}/key.pem"
    ];
  };

  users.users.${userName} = {
    isNormalUser = true;
    linger = true;
    shell = pkgs.zsh;
    extraGroups =
      [
        "audio"
        "video"
        "wheel"
      ]
      ++ ifTheyExist [
        "disk"
        "docker"
        "forgejo"
        "git"
        "grafana"
        "input"
        "jellyfin"
        "jupyter"
        "kvm"
        "libvirtd"
        "media"
        "network"
        "networkmanager"
        "opencloud"
        "podman"
        "private"
        "storage"
        "transmission"
      ];
    hashedPasswordFile = config.sops.secrets."passwd/${userName}/${hostName}".path;
    packages = with pkgs; [
      home-manager
      protonmail-desktop
    ];
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDLoBbnz9XBvuq7QIUT1cPpyn32PWJFEnH1tPJAidJvO phdenzel@phinix"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFyUOUvvJENjM7fNdGW/9ljjJnPEGHlt1pYFYRx2mZIW phdenzel@sol"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOr6HdrDEH1BztobKQo9xZqlqqYUEWTuz5+QricptROm phdenzel@fenrix"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIGZofJltIURsWCGEc+H5wyp4WJ3GGkcjPR5THptcR1dg phdenzel@asahi"
    ];
  };

  home-manager.users.${userName} = {
    imports = [
      ./_configs/gpg/key-pwds.nix
      ./_configs/gpg/gpg.nix
      ./_configs/gpg/agent.nix
    ];
    programs.gpg.settings.default-key = lib.mkDefault "629FC7317EFB4935";
    herdr-desktop.enable = false;
    services.syncthing = {
      guiCredentials = {
        username = "${userName}";
        passwordFile = "${config.sops.secrets."syncthing/${userName}/${hostName}/password".path}";
      };
      key = "${config.sops.secrets."syncthing/${userName}/${hostName}/key.pem".path}";
      cert = "${config.sops.secrets."syncthing/${userName}/${hostName}/cert.pem".path}";
    };
    wayland.windowManager.hyprland.settings.monitor = {
      output = "DP-1";
      mode = "2560x1440@60.0";
      position = "0x0";
      scale = 2;
    };
    stylix = {
      image = inputs.phd-wallpapers + "/serenity_4k.png";
      imageScalingMode = "fill";
    };
    services.hyprpaper.settings.wallpaper = [
      {
        monitor = "";
        path = "${inputs.phd-wallpapers}/serenity_4k.png";
      }
    ];
  };
}
