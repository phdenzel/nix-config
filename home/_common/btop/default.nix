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
    # btop-rocm is x86_64-linux only (ROCm); btop-cuda for kvasir, plain btop on darwin
    package =
      if pkgs.stdenv.hostPlatform.isDarwin
      then pkgs.btop
      else if pkgs.stdenv.hostPlatform.isAarch64
      then pkgs.btop-cuda
      else pkgs.btop-rocm;
    settings = {
      color_theme = lib.mkOverride 99 "${config.colorScheme.slug}";
      theme_background = lib.mkOverride 99 true;
    };
  };
}
