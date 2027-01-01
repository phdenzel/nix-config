# Support for NVIDIA GB10 systems (ThinkStation PGX, DGX Spark).
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.hardware.gb10;
in {
  options.hardware.gb10 = {
    enable = lib.mkEnableOption "kernel and tuning for NVIDIA GB10 systems";
    driver.enable = lib.mkEnableOption "the NVIDIA GPU driver" // {default = true;};
    cuda.enable = lib.mkEnableOption "CUDA support in nixpkgs, built for the GB10 GPU only";
    gpuClockLimit = lib.mkOption {
      description = "Maximum GPU clock in MHz. Lower it if the machine switches off under sustained load.";
      type = lib.types.nullOr lib.types.ints.positive;
      default = null;
      example = 2300;
    };
  };

  config = lib.mkIf cfg.enable (lib.mkMerge [
    {
      boot = {
        kernelPackages = lib.mkOverride 90 (pkgs.linuxPackagesFor pkgs.linux-nvidia-gb10);
        kernelParams = [
          "console=tty0"
          "init_on_alloc=0"
          "initcall_blacklist=tegra234_cbb_init,power_wrap_init"
          "iommu.passthrough=0"
          "kho=off"
          "pci=pcie_bus_safe"
        ];
        initrd.availableKernelModules = ["nvme" "uas" "usb_storage" "usbhid" "xhci_plat_hcd"];
        # r8169 also claims this NIC, but only r8127 supports it properly.
        extraModprobeConfig = ''
          alias pci:v000010ECd00008127sv*sd*bc*sc*i* r8127
          options cppc_cpufreq auto_sel_mode=1
          options sbsa_gwdt action=1
        '';
      };

      powerManagement.cpuFreqGovernor = lib.mkDefault "performance";
      systemd.sleep.settings.Sleep.AllowSuspend = false;

      security.pam.loginLimits = [
        {
          domain = "*";
          type = "-";
          item = "memlock";
          value = "unlimited";
        }
      ];
    }

    (lib.mkIf cfg.driver.enable {
      services.xserver.videoDrivers = ["nvidia"];
      hardware.graphics.enable = true;
      hardware.nvidia = {
        open = true;
        package = config.boot.kernelPackages.nvidiaPackages.latest;
        modesetting.enable = true;
        nvidiaPersistenced = true;
        nvidiaSettings = false;
      };
      hardware.nvidia-container-toolkit.enable = true;
    })

    (lib.mkIf cfg.cuda.enable {
      nixpkgs.config = {
        cudaSupport = true;
        cudaCapabilities = ["12.0" "12.1"];
      };
    })

    (lib.mkIf (cfg.driver.enable && cfg.gpuClockLimit != null) {
      systemd.services.gb10-gpu-clock-limit = {
        description = "Limit the GB10 GPU clock";
        wantedBy = ["multi-user.target"];
        after = ["nvidia-persistenced.service"];
        wants = ["nvidia-persistenced.service"];
        serviceConfig = {
          Type = "oneshot";
          RemainAfterExit = true;
          ExecStart = "${lib.getExe' config.hardware.nvidia.package.bin "nvidia-smi"} --lock-gpu-clocks=0,${toString cfg.gpuClockLimit}";
          ExecStop = "${lib.getExe' config.hardware.nvidia.package.bin "nvidia-smi"} --reset-gpu-clocks";
        };
      };
    })
  ]);
}
