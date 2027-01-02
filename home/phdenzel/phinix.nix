{inputs, ...}: {
  imports = [
    ./_configs/gpg
  ];
  gpuVendor = "amd";
  syncthingCredentials = {
    enable = true;
    host = "phinix";
  };
  wayland.windowManager.hyprland.settings.monitor = {
    output = "DP-3";
    mode = "7680x2160@120.0";
    position = "0x0";
    scale = 2;
  };
  stylix = {
    image = inputs.phd-wallpapers + "/ethereal_4k.png";
    imageScalingMode = "fill";
  };
  services.hyprpaper.settings.wallpaper = [
    {
      monitor = "";
      path = "${inputs.phd-wallpapers}/ethereal_4k.png";
    }
  ];
}
