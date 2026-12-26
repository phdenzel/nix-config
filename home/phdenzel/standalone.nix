# Settings a NixOS/darwin host passes to home-manager, for standalone use.
{inputs, ...}: {
  imports = [inputs.stylix.homeModules.stylix];
  fonts.fontconfig.enable = true;
  stylix = {
    enable = true;
    autoEnable = false;
  };
}
