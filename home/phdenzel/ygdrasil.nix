{
  inputs,
  lib,
  ...
}: {
  imports = [
    ./_configs/gpg/key-pwds.nix
    ./_configs/gpg/gpg.nix
    ./_configs/gpg/agent.nix
  ];
  programs.gpg.settings.default-key = lib.mkDefault "629FC7317EFB4935";
  herdr-desktop.enable = false;
  gpuVendor = "amd";
  syncthingCredentials = {
    enable = true;
    host = "ygdrasil";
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
}
