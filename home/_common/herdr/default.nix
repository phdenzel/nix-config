{
  config,
  lib,
  pkgs,
  ...
}: let
  # Unstable's zig fails to bootstrap with darwin's newer clang; stable's same-version zig is cached.
  withZig = pkg:
    if pkgs.stdenv.hostPlatform.isDarwin
    then pkg.override {inherit (pkgs.stable) zig_0_16;}
    else pkg;
  herdr-core = withZig pkgs.herdr-core;
  herdr-desktop = withZig (pkgs.herdr-desktop.override {inherit herdr-core;});
in {
  options.herdr-desktop = {
    enable = lib.mkEnableOption "the Herdr desktop app (needs a graphical session)" // {default = true;};
  };

  config = {
    programs.herdr = {
      enable = true;
      package = withZig pkgs.herdr;
      settings = {
        onboarding = false;
        terminal = {
          default_shell = "zsh";
          new_cwd = "follow";
        };
        keys.prefix = "ctrl+z";
        ui = {
          toast.delivery = "herdr";
          sound.enabled = false;
        };
      };
    };

    home.packages = [herdr-core] ++ lib.optional config.herdr-desktop.enable herdr-desktop;

    xdg.configFile."herdr-app/themes/${config.colorScheme.slug}.json" = lib.mkIf config.herdr-desktop.enable {
      text = builtins.toJSON (with config.colorScheme.palette; {
        background = "#${base}";
        foreground = "#${text}";
        selection = "#${overlay1}";
        cursor = "#${blue}";
        ansi = map (c: "#${c}") [
          base
          red
          green
          yellow
          blue
          pink
          teal
          subtext0
          surface1
          ruby
          viridis
          sand
          indigo
          magenta
          cyan
          white
        ];
      });
    };
  };
}
