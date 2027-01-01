# Custom nix packages
# You can build them using 'nix build .#example'
{pkgs, ...}: rec {
  comfy-cli = pkgs.callPackage ./comfy-cli {};
  comfy-mcp = pkgs.callPackage ./comfy-mcp {inherit comfy-cli;};
  dgx-dashboard = pkgs.callPackage ./dgx-dashboard {};
  linux-nvidia-gb10 = pkgs.callPackage ./linux-nvidia-gb10 {kernelPatches = [];};
  nvidia-sync = pkgs.callPackage ./nvidia-sync {};
}
