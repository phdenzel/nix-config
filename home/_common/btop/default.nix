{
  config,
  lib,
  pkgs,
  ...
}: {
  imports = [
    ./theme.nix
  ];
  programs.btop = {
    enable = true;
    package =
      if config.gpuVendor == "amd"
      then pkgs.btop-rocm
      else if config.gpuVendor == "nvidia"
      then pkgs.btop-cuda
      else pkgs.btop;
    settings = {
      color_theme = lib.mkOverride 99 "${config.colorScheme.slug}";
      theme_background = lib.mkOverride 99 true;
    };
  };
}
