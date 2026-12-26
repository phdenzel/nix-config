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
    mode = "1920x1080@60.0";
    position = "0x0";
    scale = 1;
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
