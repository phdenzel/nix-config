{
  pkgs,
  lib,
  ...
}:
with lib; {
  # Darwin takes the stable pin: unstable's gfxstream (via krunkit) fails with newer clang.
  environment.systemPackages = with (
    if pkgs.stdenv.hostPlatform.isDarwin
    then pkgs.stable
    else pkgs
  ); [
    podman
    podman-compose
    podman-desktop
  ];
}
