{
  inputs,
  lib,
  pkgs,
  ...
}: let
  hermes = inputs.hermes-agent;
  # hermes-agent re-applies NixOS/patchelf#672 on top of nixpkgs' patchelf, which
  # already ships it since 0.19.3; drop once upstream removes `patchelfFixed`.
  patchelf = pkgs.patchelf // {overrideAttrs = _: pkgs.patchelf;};
  pmPackages = lib.filterAttrs (_: lib.isDerivation) (
    pkgs.callPackage "${hermes}/nix/pm-packages.nix" {inherit patchelf;}
  );
in {
  imports = [hermes.homeManagerModules.default];

  services.hermes-agent.package = hermes.packages.${pkgs.stdenv.hostPlatform.system}.default.override {
    inherit pmPackages;
  };

  programs.hermes-agent.enable = true;
}
