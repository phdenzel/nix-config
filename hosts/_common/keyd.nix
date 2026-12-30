# Home row mods for built-in laptop keyboards (same layout as the ZMK Aurora Corne)
{lib, ...}: let
  idleTimeout = 150;
  holdTimeout = 220;
  homeRowMod = layer: key: "lettermod(${layer}, ${key}, ${toString idleTimeout}, ${toString holdTimeout})";
in {
  services.keyd = {
    enable = true;
    keyboards.internal = {
      ids = lib.mkDefault ["0001:0001"];
      settings.main = {
        a = homeRowMod "alt" "a";
        s = homeRowMod "shift" "s";
        d = homeRowMod "control" "d";
        f = homeRowMod "meta" "f";
        j = homeRowMod "altgr" "j";
        k = homeRowMod "shift" "k";
        l = homeRowMod "control" "l";
        semicolon = homeRowMod "meta" "semicolon";
      };
    };
  };

  environment.etc."libinput/local-overrides.quirks".text = ''
    [keyd virtual keyboard]
    MatchUdevType=keyboard
    MatchName=keyd virtual keyboard
    AttrKeyboardIntegration=internal
  '';
}
