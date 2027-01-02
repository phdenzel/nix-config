{lib, ...}:
with lib; {
  options.gpuVendor = mkOption {
    description = "Vendor of the host's GPU, for programs that need a vendor-specific build or setting.";
    type = types.nullOr (types.enum ["amd" "nvidia"]);
    default = null;
  };
}
