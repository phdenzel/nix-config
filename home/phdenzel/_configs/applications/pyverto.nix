{pkgs, ...}: {
  home.packages = let
    rev = "077d8c850df17a9e084ae005c0a3f551bd677e10";
    default = builtins.fetchurl {
      url = "https://raw.githubusercontent.com/phdenzel/pyverto/${rev}/default.nix";
      sha256 = "sha256:1cxcxd7j4kfz0fiibiqb9haddni8ilybwiwxsrsq9sdqgpi8qm9b";
    };
    pyverto = pkgs.callPackage default {
      src = pkgs.fetchFromGitHub {
        owner = "phdenzel";
        repo = "pyverto";
        inherit rev;
        sha256 = "sha256-CGJFjSvNfop8naB61nx76n7Y8Z0vnDUkep+c6ccQ7sk=";
      };
    };
  in
    [
      pyverto
    ];
}
