# This is the disko configuration for my ThinkStation PGX
# From a single NVME drive, it creates a "nixos" volume with an ESP, swap, and a btrfs partition
# (subvol @rootfs, @nix, @var, @home, @snapshots, and @scratch, @data, @games, @virt under /scratch)
{...}: let
  subvolume = name: mountpoint: extraOptions: {
    ${name} = {
      inherit mountpoint;
      mountOptions = ["subvol=${name}" "compress=zstd"] ++ extraOptions;
    };
  };
in {
  disko.devices.disk.nixos = {
    type = "disk";
    device = "/dev/disk/by-id/nvme-Corsair_MP700_MICRO_AD0WB6394001T8";
    content = {
      type = "gpt";
      partitions = {
        ESP = {
          priority = 1;
          label = "EFI";
          type = "EF00";
          start = "64M";
          end = "1G";
          content = {
            type = "filesystem";
            extraArgs = ["-n" "BOOT"];
            format = "vfat";
            mountpoint = "/boot";
          };
        };
        swap = {
          label = "swap";
          size = "32G";
          content = {
            type = "swap";
            discardPolicy = "both";
            extraArgs = ["-L swap"];
          };
        };
        root = {
          label = "root";
          size = "100%";
          content = {
            type = "btrfs";
            extraArgs = ["-L root"];
            subvolumes =
              subvolume "@rootfs" "/" ["noatime"]
              // subvolume "@nix" "/nix" ["noatime"]
              // subvolume "@var" "/var" ["noatime"]
              // subvolume "@home" "/home" []
              // subvolume "@snapshots" "/snapshots" ["noatime"]
              // subvolume "@scratch" "/scratch" ["noatime"]
              // subvolume "@data" "/scratch/data" ["noatime"]
              // subvolume "@games" "/scratch/games" ["noatime"]
              // subvolume "@virt" "/scratch/virt" ["noatime"];
          };
        };
      };
    };
  };
}
