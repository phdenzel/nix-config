# This is the disko configuration for my work laptop
# From a single nvme drive, it creates
# 1) ESP partition (GRUB EFI binary only)
# 2) LUKS2 partition with an LVM volume group
#    - swap volume (sized for hibernation)
#    - root btrfs volume (subvol @rootfs incl. /boot, @nix, @var, @home, @snapshots, @scratch)
# Devices in fenrix:
# - nixos:  nvme0n1 (/dev/nvme0n1)
{...}: {
  disko.devices = {
    disk = {
      nixos = {
        type = "disk";
        device = "/dev/nvme0n1";
        content = {
          type = "gpt";
          partitions = {
            ESP = {
              priority = 1;
              label = "EFI";
              type = "EF00";
              start = "64M"; # A small mod8 offset, just because...
              end = "1G";
              content = {
                type = "filesystem";
                extraArgs = ["-n" "BOOT"];
                format = "vfat";
                mountpoint = "/boot/efi";
                mountOptions = ["umask=0077"];
              };
            };
            crypted = {
              label = "crypted";
              size = "100%";
              content = {
                type = "luks";
                name = "crypted";
                # GRUB cannot reliably unlock argon2 key slots
                extraFormatArgs = ["--type" "luks2" "--pbkdf" "pbkdf2"];
                additionalKeyFiles = ["/tmp/initrd.key"];
                settings.allowDiscards = true;
                content = {
                  type = "lvm_pv";
                  vg = "fenrix";
                };
              };
            };
          };
        };
      };
    };
    lvm_vg.fenrix = {
      type = "lvm_vg";
      lvs = {
        swap = {
          size = "136G";
          content = {
            type = "swap";
            extraArgs = ["-L" "swap"];
            resumeDevice = true;
          };
        };
        root = {
          size = "100%FREE";
          content = {
            type = "btrfs";
            extraArgs = ["-L" "root"];
            subvolumes = {
              "@rootfs" = {
                mountpoint = "/";
                mountOptions = ["subvol=@rootfs" "compress=zstd" "noatime"];
              };
              "@nix" = {
                mountpoint = "/nix";
                mountOptions = ["subvol=@nix" "compress=zstd" "noatime"];
              };
              "@var" = {
                mountpoint = "/var";
                mountOptions = ["subvol=@var" "compress=zstd" "noatime"];
              };
              "@home" = {
                mountpoint = "/home";
                mountOptions = ["subvol=@home" "compress=zstd"];
              };
              "@snapshots" = {
                mountpoint = "/snapshots";
                mountOptions = ["subvol=@snapshots" "compress=zstd" "noatime"];
              };
              "@scratch" = {
                mountpoint = "/scratch";
                mountOptions = ["subvol=@scratch" "compress=zstd" "noatime"];
              };
            };
          };
        };
      };
    };
  };
}
