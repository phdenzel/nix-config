{inputs, ...}: {
  imports = [
    ./_configs/gpg/key-pwds.nix
    ./_configs/gpg/gpg.nix
    ./_configs/gpg/agent.nix
  ];
  gpuVendor = "amd";
  syncthingCredentials = {
    enable = true;
    host = "sol";
  };
  # wayland.windowManager.hyprland.settings.monitor = [
  #   "HDMI-1, 3840x1080@60.0, 0x0, 1"
  # ];
  stylix = {
    image = inputs.phd-wallpapers + "/noctilusent_4k.png";
    imageScalingMode = "fill";
  };
  services.hyprpaper.settings.wallpaper = [
    {
      monitor = "";
      path = "${inputs.phd-wallpapers}/noctilusent_4k.png";
    }
  ];
}
