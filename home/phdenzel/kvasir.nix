{inputs, ...}: {
  imports = [
    ./_configs/gpg/key-pwds.nix
    ./_configs/gpg/gpg.nix
    ./_configs/gpg/agent.nix
  ];
  gpuVendor = "nvidia";
  syncthingCredentials = {
    enable = true;
    host = "kvasir";
  };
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
