# AMD ROCm compute runtime (linux-only)
{pkgs, ...}: {
  # Radeon RX 7900 XTX (phinix), Radeon 8060S Strix Halo (sol)
  nixpkgs.config.rocmTargets = ["gfx1100" "gfx1151"];
  environment.systemPackages = with pkgs; [
    rocmPackages.clr
  ];
}
