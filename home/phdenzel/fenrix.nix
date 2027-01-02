{
  inputs,
  lib,
  ...
}: {
  imports = [
    ./_configs/gpg/key-pwds.nix
    ./_configs/gpg/gpg.nix
    ./_configs/gpg/agent.nix
    ../_common/syncthing/spec.nix
    ../_common/tailscale
  ];
  programs.gpg.settings.default-key = lib.mkDefault "629FC7317EFB4935";
  gpuVendor = "amd";
  syncthingCredentials = {
    enable = true;
    host = "fenrix";
  };
  syncthingSpec = {
    enable = true;
    deactivatedFolders = ["Music" "Pictures"];
  };
  wayland.windowManager.hyprland.settings.monitor = {
    output = "eDP-1";
    mode = "preferred";
    position = "0x0";
    scale = 1.5;
  };
  programs.waybar = {
    settings.mainBar = {
      height = lib.mkForce 24;
      tray.icon-size = lib.mkForce 16;
      "wlr/taskbar".icon-size = lib.mkForce 16;
    };
    style = lib.mkAfter ''
      * { font-size: 14px; }
      tooltip label { font-size: 12px; }
      #custom-nixos { font-size: 20px; padding: 0px 18px 0px 8px; }
      #custom-lock, #custom-suspend, #custom-logout, #custom-reboot, #custom-turnoff { font-size: 14px; padding: 0px 6px; }
      #idle_inhibitor { font-size: 18px; padding: 0px 8px 0px 18px; }
      #custom-apps, #custom-clipboard, #mpris, #cpu, #custom-amd, #memory, #disk, #power-profiles-daemon, #network, #bluetooth, #battery, #wireplumber, #custom-hyprsunset-temp, #custom-hyprsunset-gamma, #custom-notification { min-width: 22px; padding: 4px 7px; }
      #workspaces { padding: 4px; }
      #workspaces button.active { min-width: 22px; }
    '';
  };
  stylix = {
    image = inputs.phd-wallpapers + "/gate_4k.png";
    imageScalingMode = "fill";
  };
  services.hyprpaper.settings.wallpaper = [
    {
      monitor = "";
      path = "${inputs.phd-wallpapers}/gate_4k.png";
    }
  ];
}
