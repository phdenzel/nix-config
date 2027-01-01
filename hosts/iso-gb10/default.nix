# Installer image for NVIDIA GB10 systems, based on ../iso
{lib, ...}: {
  imports = [
    ../iso
    ../../modules/gb10.nix
  ];

  hardware.gb10 = {
    enable = true;
    driver.enable = false;
  };

  # The installer's generic driver list includes boards this kernel doesn't support.
  boot.initrd.allowMissingModules = true;

  networking.hostName = lib.mkForce "nixos-iso-gb10";
}
