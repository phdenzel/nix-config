# NixOS configuration file for phinix
{
  pkgs,
  lib,
  config,
  inputs,
  outputs,
  ...
}: let
  hostName = "sol";
in {
  imports = [
    ../_common # default nix (and sops-nix) configuration
    ../_common/nfs.nix # NFS mounts
    ../_common/smb.nix # SMB mounts (private, backups)
    ../_common/sddm.nix # display manager
    ../_common/hyprland.nix # window manager
    ../_common/usb-wakeup.nix # wake from suspend via USB keyboard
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
    ../_common/harmonia-upload.nix # upload local builds to the binary cache
    ../_common/jupyterhub.nix # computing tool collection
    ../_common/ollama.nix # local LLM services
    ../_common/comfyui.nix # comfyUI image generation tool
    ../_common/graphical.nix # graphical applications
    # ../_common/ghostfolio.nix # wealth management tool
    ../_common/comm.nix # communication apps
    ../_common/tx-rx.nix # transmission / reception
    ../_common/mux.nix # muxing tool collection
    ../_common/games.nix # Gaming utils
    ../_common/texlive.nix # full TeXLive package
    ../_common/vpn-zhaw.nix # VPN for work
    ../_srv/glances.nix  # for homepage-dashboard
    ../_srv/traefik  # local reverse proxy
    ../../modules # Internationalization configs
    inputs.hardware.nixosModules.common-cpu-amd-zenpower
    inputs.hardware.nixosModules.common-gpu-amd
    inputs.hardware.nixosModules.common-pc-ssd
  ];

  boot = {
    # Kernel
    kernelPackages = pkgs.linuxPackages_latest;
    kernelModules = ["sg"];  # for disk drives
    # Bootloader
    #loader.systemd-boot.enable = true;
    #loader.systemd-boot.editor = false;
    loader.efi.canTouchEfiVariables = true;
    loader.grub.enable = true;
    loader.grub.efiSupport = true;
    loader.grub.devices = ["nodev"];
    supportedFilesystems = ["nfs"];
    # /tmp as tmpfs
    tmp = {
      useTmpfs = true;
      tmpfsSize = "24%";
      cleanOnBoot = (!config.boot.tmp.useTmpfs);
    };
    # Cross building
    binfmt.emulatedSystems = [
      "aarch64-linux"
    ];
    # Boot screen
    # plymouth.enable = mkDefault true;
  };

  # File system configuration
  services.btrfs.autoScrub = {
    enable = true;
    interval = "weekly";
    fileSystems = ["/" "/scratch"];
  };

  # Build parallelism: 32 cores, but ROCm/CUDA-enabled rebuilds are memory
  # hogs (~2-4 GiB per linker job), so cap the total at 4 jobs x 8 threads.
  nix.settings = {
    max-jobs = 4;
    cores = 8;
  };

  # Hardware customization
  services.power-profiles-daemon.enable = true;
  nixpkgs.config.rocmSupport = true;
  services.ollama.package = lib.mkForce pkgs.ollama-rocm;
  services.comfyui.dataDir = "/scratch/data/comfyUI";
  # ComfyUI's pytorch attention produces garbled images on gfx1151 (ROCm 7.2, torch 2.14)
  services.comfyui.extraArgs = ["--use-split-cross-attention"];
  # systemd.tmpfiles.rules = with pkgs;
  #   mkDefault [
  #     "L+    /opt/rocm/hip   -    -    -     -    ${rocmPackages.clr}"
  #   ];

  # Language customization (see ../../modules)
  intl.defaultLocale = "en_US";
  intl.extraLocale = "de_CH";

  # Root configuration
  sops-host.enable = true;
  users.users.root = {
    hashedPasswordFile = config.sops.secrets."passwd/${hostName}".path;
    # openssh.authorizedKeys.keys = [
    #   "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDLoBbnz9XBvuq7QIUT1cPpyn32PWJFEnH1tPJAidJvO phdenzel@phinix"
    # ];
  };

  # Networking
  networking = {
    hostName = "${hostName}";
    hostId = "10db7abc";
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
        disable-user-service-publishing = false;
        publish-addresses = true;
        publish-domain = true;
        publish-hinfo = true;
        publish-workstation = true;
      };
    };
  };

  # System-wide packages
  environment.defaultPackages = [];
  environment.systemPackages = with pkgs; [
    btop-rocm
    caligula
    clinfo
    exfat
    exfatprogs
    # fancontrol-gui
    gparted
    jabref
    lact
    libva-utils
    lm_sensors
    networkmanagerapplet
    nvidia-sync
    pavucontrol
    podman-desktop
    polychromatic
    razergenie
    oskar-full
    rocmPackages.rocm-smi
    rocmPackages.rocminfo
    stable.rgp
    vdpauinfo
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
    fwupd.enable = true;
    hardware.openrgb.enable = true;
    hardware.openrgb.package = pkgs.openrgb-with-all-plugins;
    playerctld.enable = true;
    printing.enable = true;
    printing.cups-pdf.enable = true;
    printing.drivers = with pkgs; [
      hplip
    ];
    udisks2.enable = true;
  };
  
  # Hardware
  hardware = {
    bluetooth.enable = true;
    openrazer.enable = true;
    openrazer.batteryNotifier.enable = true;
    # fancontrol.enable = true;
    # fancontrol.config = {};
  };

  system.stateVersion = "25.05";
}
