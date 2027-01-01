# NixOS configuration file for fenrix
{
  pkgs,
  lib,
  config,
  inputs,
  ...
}: let
  hostName = "fenrix";
in {
  imports = [
    ../_common # default nix (and sops-nix) configuration
    ../_common/nfs.nix # NFS mounts
    ../_common/smb.nix # SMB mounts (private, backups)
    ../_common/sddm.nix # display manager
    ../_common/hyprland.nix # window manager
    ../_common/keyd.nix # home row mods on the built-in keyboard
    ../_common/kde.nix # desktop as fallback when window managers are bricked
    # ../_common/gnome.nix
    ../_common/fonts.nix # font packages
    ../_common/thunar.nix # file manager
    ../_common/security.nix # security configs
    ../_common/openssh.nix # openSSH configs
    ../_common/crypt-utils.nix # cryptographic tool collection
    ../_common/emacs.nix # editor and god tool
    ../_common/cli-utils.nix # cli tool collection
    ../_common/dev-utils.nix # dev tool collection
    ../_common/dev-linux.nix # linux-only dev tools
    ../_common/cuda.nix # NVIDIA CUDA toolkit
    ../_common/rocm.nix # AMD ROCm runtime
    ../_common/nix-ld.nix # loader for non-Nix binaries
    ../_common/jupyterhub.nix # computing tool collection
    ../_common/ollama.nix # local LLM services
    ../_common/comfyui.nix # comfyUI image generation tool
    ../_common/containerization.nix # podman and oci utils
    ../_common/virtualization.nix # podman as virtualization agent
    ../_common/graphical.nix # graphical applications
    ../_common/comm.nix # communication apps
    ../_common/tx-rx.nix # transmission / reception
    ../_common/mux.nix # muxing tool collection
    ../_common/games.nix # Gaming utils
    ../_common/texlive.nix # full TeXLive package
    ../_common/zhaw.nix # Wi-Fi and VPN for work
    ../_common/borg.nix # monthly borg backup to ygdrasil
    ../_common/tailscale.nix # VPN for home (headscale)
    ../_srv/glances.nix  # for homepage-dashboard
    ../_srv/traefik  # local reverse proxy
    ../../modules # Internationalization configs
    inputs.hardware.nixosModules.common-cpu-amd
    inputs.hardware.nixosModules.common-cpu-amd-pstate
    inputs.hardware.nixosModules.common-gpu-amd
    inputs.hardware.nixosModules.common-pc-laptop-ssd
  ];

  boot = {
    # Kernel
    kernelPackages = pkgs.linuxPackages_latest;
    kernelParams = ["ttm.pages_limit=25165824"]; # 96 GiB of unified memory for the GPU
    # Bootloader
    #loader.systemd-boot.enable = true;
    #loader.systemd-boot.editor = false;
    loader.efi.canTouchEfiVariables = true;
    loader.efi.efiSysMountPoint = "/boot/efi";
    loader.grub.enable = true;
    loader.grub.efiSupport = true;
    loader.grub.devices = ["nodev"];
    loader.grub.enableCryptodisk = true;
    # Unlock LUKS in the initrd with a key file, GRUB has already asked for the passphrase
    initrd.secrets."/initrd.key" = "/etc/secrets/initrd.key";
    initrd.luks.devices.crypted.keyFile = "/initrd.key";
    supportedFilesystems = ["nfs"];
    # /tmp as tmpfs
    tmp = {
      useTmpfs = false;
      tmpfsSize = "5%";
      cleanOnBoot = (!config.boot.tmp.useTmpfs);
    };
    # Boot screen
    # plymouth.enable = mkDefault true;
  };

  # The initrds in /boot contain the LUKS key file
  systemd.tmpfiles.rules = ["z /boot 0700 root root -"];

  # Hardware customization
  nixpkgs.config.rocmSupport = true;
  services.ollama.package = lib.mkForce pkgs.ollama-rocm;
  services.comfyui.dataDir = "/scratch/data/comfyUI";
  # ComfyUI's pytorch attention produces garbled images on gfx1151 (ROCm 7.2, torch 2.14)
  services.comfyui.extraArgs = ["--use-split-cross-attention"];
  nix.settings = {
    max-jobs = 4;
    cores = 8;
  };
  services.earlyoom.freeSwapThreshold = lib.mkForce 100;

  # Suspend settings
  powerManagement.enable = true;
  services.power-profiles-daemon.enable = true;
  systemd.sleep.settings.Sleep = {
    HibernateDelaySec = "30m";
    SuspendState = "mem";
  };
  services.logind = {
    settings.Login = {
      HandleLidSwitch = "suspend";
      HandlePowerKey = "hibernate";
      HandlePowerKeyLongPress = "poweroff";
    };
  };

  # File system configuration
  services.btrfs.autoScrub = {
    enable = true;
    interval = "weekly";
    fileSystems = ["/"];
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
    ];
  };

  # Networking
  networking = {
    hostName = "${hostName}";
    hostId = "42b816d1";
    networkmanager.enable = true;
    enableIPv6 = false;
  };
  systemd.services.NetworkManager-wait-online.enable = false;
  zhaw.hostName = "clt-mob-t-8422";

  # Local networking
  services.avahi = {
    enable = true;
    nssmdns4 = true;
    openFirewall = true;
    settings.server.domain-name = "local";
  };

  # Bluetooth
  hardware.bluetooth.enable = true;

  # System-wide packages
  environment.defaultPackages = [];
  environment.systemPackages = with pkgs; [
    btop-rocm
    clinfo
    exfat
    exfatprogs
    gparted
    jabref
    lact
    libva-utils
    lm_sensors
    networkmanagerapplet
    nvidia-sync
    pavucontrol
    podman-desktop
    rocmPackages.rocm-smi
    rocmPackages.rocminfo
    udiskie
    usbutils
  ];

  # System-wide programs
  programs = {
    firefox.enable = true;
    thunderbird.enable = true;
    winbox.enable = true;
    winbox.package = pkgs.winbox4;
  };

  # System-wide services
  services = {
    blueman.enable = true;
    gnome.gnome-keyring.enable = true;
    gvfs.enable = true;
    # fprintd.enable = true;
    fwupd.enable = true;
    playerctld.enable = true;
    printing.enable = true;
    printing.cups-pdf.enable = true;
    printing.drivers = with pkgs; [
      hplip
    ];
    udisks2.enable = true;
  };

  system.stateVersion = "27.05";
}
