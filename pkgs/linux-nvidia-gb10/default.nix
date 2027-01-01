# NVIDIA's kernel for the GB10 (ThinkStation PGX, DGX Spark).
# Update with `just update-gb10-kernel <tag>`.
{
  lib,
  callPackage,
  fetchFromGitHub,
  fetchpatch,
  linuxManualConfig,
  features ? {},
  kernelPatches,
  randstructSeed ? "",
}: let
  source = lib.importJSON ./source.json;
  src = fetchFromGitHub {
    owner = "NVIDIA";
    repo = "NV-Kernels";
    inherit (source) tag hash;
  };
  kernel = linuxManualConfig {
    pname = "linux-nvidia-gb10";
    inherit (source) version;
    inherit src;
    configfile = ./config;
    buildDTBs = false;
    features =
      {
        efiBootStub = true;
        netfilterRPFilter = true;
      }
      // features;
    kernelPatches =
      [
        {
          name = "tools-128-bit-types";
          patch = fetchpatch {
            url = "https://github.com/torvalds/linux/commit/10a47fb67340bca274276faf855d7d460afd9a7a.patch";
            hash = "sha256-w6ZnvodW2kS3bqtZVvVN5qDt1Zc7fJvnywki3MBsER0=";
          };
        }
      ]
      ++ kernelPatches;
    inherit randstructSeed;
    extraMeta = {
      description = "NVIDIA Linux kernel for GB10 systems";
      homepage = "https://github.com/NVIDIA/NV-Kernels";
      platforms = ["aarch64-linux"];
    };
  };
in
  kernel.overrideAttrs (old: {
    passthru =
      (old.passthru or {})
      // {
        generatedConfig = callPackage ./generate-config.nix {inherit src kernel;};
      };
  })
