# Per-host user config for the darwin host `asahi`.
{
  pkgs,
  inputs,
  system,
  ...
}: let
  userName = "phdenzel";
  hostName = "asahi";
in {
  imports = [
    inputs.sops-nix.darwinModules.sops
    ../../home/_common/sops.nix
    inputs.home-manager.darwinModules.home-manager
  ];

  sops-user = {
    enable = true;
    user = "${userName}";
    host = "${hostName}";
    usersRoot = "/Users";
    sshKeys = ["id_ed25519" "gh_id_ed25519" "dgx_id_ed25519" "ghzhaw_id_ed25519" "iso_id_ed25519"];
    gpgKeys = ["pwds"];
  };

  users.users.${userName} = {
    name = "${userName}";
    home = "/Users/${userName}";
    shell = pkgs.zsh;
  };

  home-manager = {
    extraSpecialArgs = {inherit inputs system;};
    useGlobalPkgs = true;
    useUserPackages = true;
    users.${userName}.imports = [
      ../../home/phdenzel
      ../../home/phdenzel/asahi.nix
    ];
  };
}
