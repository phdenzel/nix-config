# NixOS configuration file for kvasir
{
  pkgs,
  lib,
  config,
  ...
}: let
  hostName = "kvasir";
in {
  imports = [
    ../_common # default nix (and sops-nix) configuration
    ../_common/nfs.nix # NFS mounts
    ../_common/sddm.nix # display manager
    ../_common/hyprland.nix # window manager
    ../_common/fonts.nix # font packages
    ../_common/cuda.nix # NVIDIA CUDA toolkit
    ../_common/ollama.nix # local LLM services
    ../_common/security.nix # security configs
    ../_common/openssh.nix # openSSH configs
    ../_common/crypt-utils.nix # cryptographic tool collection
    ../_common/emacs.nix # editor and god tool
    ../_common/cli-utils.nix # cli tool collection
    ../_common/dev-utils.nix # dev tool collection
    ../_common/dev-linux.nix # linux-only dev tools
    ../_common/nix-ld.nix # loader for non-Nix binaries
    ../_common/harmonia-upload.nix # upload local builds to the binary cache
    ../_common/virtualization.nix # podman
    ../_srv/glances.nix # for homepage-dashboard
    ../_srv/traefik # local reverse proxy
    ../_srv/traefik/dgx-dashboard.nix # https://dgx-dashboard.home
    ../../modules # GB10 support, DGX tools, vLLM, internationalization configs
  ];

  # GB10 hardware
  hardware.gb10 = {
    enable = true;
    cuda.enable = true;
  };
  services.dgx-dashboard.enable = true;

  services.ollama.package = pkgs.ollama-cuda;

  boot = {
    loader.efi.canTouchEfiVariables = true;
    loader.grub.enable = true;
    loader.grub.efiSupport = true;
    loader.grub.devices = ["nodev"];
    supportedFilesystems = ["nfs"];
    # /tmp as tmpfs
    tmp = {
      useTmpfs = true;
      tmpfsSize = "24%";
      cleanOnBoot = !config.boot.tmp.useTmpfs;
    };
  };

  # Headless by default; `systemctl isolate graphical.target` starts the desktop
  systemd.defaultUnit = lib.mkForce "multi-user.target";

  # File system configuration
  services.btrfs.autoScrub = {
    enable = true;
    interval = "weekly";
    fileSystems = ["/"];
  };

  # Build parallelism: 20 cores, memory shared with the GPU
  nix.settings = {
    max-jobs = 2;
    cores = 10;
  };

  # Language customization (see ../../modules)
  intl.defaultLocale = "en_US";
  intl.extraLocale = "de_CH";

  # Root configuration
  sops-host.enable = true;
  users.users.root = {
    hashedPasswordFile = config.sops.secrets."passwd/${hostName}".path;
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDLoBbnz9XBvuq7QIUT1cPpyn32PWJFEnH1tPJAidJvO phdenzel@phinix"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIFyUOUvvJENjM7fNdGW/9ljjJnPEGHlt1pYFYRx2mZIW phdenzel@sol"
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIOr6HdrDEH1BztobKQo9xZqlqqYUEWTuz5+QricptROm phdenzel@fenrix"
    ];
  };

  # Networking
  networking = {
    hostName = "${hostName}";
    hostId = "75225559";
    networkmanager.enable = true;
    enableIPv6 = false;
  };

  # Local networking
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    openFirewall = true;
    settings = {
      server.domain-name = "local";
      publish = {
        disable-publishing = false;
        publish-addresses = true;
        publish-domain = true;
        publish-workstation = true;
      };
    };
  };

  # System-wide packages
  environment.defaultPackages = [];
  environment.systemPackages = with pkgs; [
    lm_sensors
    networkmanagerapplet
    nvidia-sync
    nvme-cli
    pavucontrol
    usbutils
  ];

  # System-wide programs
  programs.firefox.enable = true;

  # System-wide services
  services = {
    fwupd.enable = true;
    gnome.gnome-keyring.enable = true;
    udisks2.enable = true;
  };

  # Hardware
  hardware.bluetooth.enable = true;

  system.stateVersion = "27.05";
}
