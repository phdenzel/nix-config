{
  config,
  lib,
  pkgs,
  ...
}: {
  options.herdr-desktop = {
    enable = lib.mkEnableOption "the Herdr desktop app (needs a graphical session)" // {default = true;};
  };

  config = {
    programs.herdr = {
      enable = true;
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

    home.packages = [pkgs.herdr-core] ++ lib.optional config.herdr-desktop.enable pkgs.herdr-desktop;
  };
}
