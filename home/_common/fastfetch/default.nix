{
  config,
  lib,
  pkgs,
  ...
}: let
  phdArkLogo = "${config.xdg.configHome}/fastfetch/logo.png";
  nvidia = config.gpuVendor == "nvidia";
in {
  home.file."${phdArkLogo}" = {
    source = ../../../assets/logos/phd-ark-256.png;
  };
  
  programs.fastfetch = {
    enable = true;
    package = lib.mkIf nvidia (pkgs.symlinkJoin {
      inherit (pkgs.fastfetch) name;
      paths = [pkgs.fastfetch];
      nativeBuildInputs = [pkgs.makeWrapper];
      postBuild = ''
        wrapProgram $out/bin/fastfetch --suffix LD_LIBRARY_PATH : /run/opengl-driver/lib
      '';
    });
    settings = {
      logo = {
        "type" = "auto";
        "source" = "${config.xdg.configHome}/fastfetch/logo.png";
      };
      display = {
        color = "bright_light_yellow";
      };
      modules = [
        {
          "type" = "title";
          "format" = "{#magenta}{user-name}{#reset_}@{#blue}{host-name}";
        }
        "separator"
        "host"
        "os"
        "kernel"
        "shell"
        "editor"
        "wm"
        "terminal"
        {
          "type" = "cpu";
          "format" = "{name}";
        }
        ({
            "type" = "gpu";
            "format" = "{name} {shared-total}";
          }
          // lib.optionalAttrs nvidia {"driverSpecific" = true;})
        "memory"
        "swap"
        {
          "type" = "disk";
          "format" = "{size-total} ({size-percentage}) [{filesystem}]";
        }
      ];
    };
  };

  # programs.zsh. = {}
}
