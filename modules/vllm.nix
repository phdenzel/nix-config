# vLLM model servers, one systemd service per model.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.vllm;
in {
  options.services.vllm = {
    package = lib.mkPackageOption pkgs "vllm" {};
    cacheDir = lib.mkOption {
      description = "Directory for downloaded models.";
      type = lib.types.path;
      default = "/var/lib/vllm";
    };
    instances = lib.mkOption {
      description = "Model servers to run.";
      default = {};
      type = lib.types.attrsOf (lib.types.submodule {
        options = {
          model = lib.mkOption {
            description = "Hugging Face model name or local path.";
            type = lib.types.str;
          };
          host = lib.mkOption {
            description = "Address to listen on.";
            type = lib.types.str;
            default = "127.0.0.1";
          };
          port = lib.mkOption {
            description = "Port to listen on.";
            type = lib.types.port;
          };
          gpuMemoryUtilization = lib.mkOption {
            description = "Share of the memory vLLM may reserve. CPU and GPU share it on GB10.";
            type = lib.types.numbers.between 0 1;
            default = 0.5;
          };
          autoStart = lib.mkOption {
            description = "Whether to start this model at boot.";
            type = lib.types.bool;
            default = false;
          };
          extraArgs = lib.mkOption {
            description = "Extra arguments for `vllm serve`.";
            type = lib.types.listOf lib.types.str;
            default = [];
          };
        };
      });
    };
  };

  config = lib.mkIf (cfg.instances != {}) {
    users.users.vllm = {
      isSystemUser = true;
      group = "vllm";
      home = cfg.cacheDir;
      extraGroups = ["render" "video"];
    };
    users.groups.vllm = {};

    systemd.tmpfiles.settings."10-vllm".${cfg.cacheDir}.d = {
      mode = "0750";
      user = "vllm";
      group = "vllm";
    };

    systemd.services =
      lib.mapAttrs' (name: instance:
        lib.nameValuePair "vllm-${name}" {
          description = "vLLM server for ${instance.model}";
          wantedBy = lib.optional instance.autoStart "multi-user.target";
          wants = ["network-online.target"];
          after = ["network-online.target" "nvidia-persistenced.service"];
          environment = {
            HF_HOME = cfg.cacheDir;
            HOME = cfg.cacheDir;
            VLLM_NO_USAGE_STATS = "1";
          };
          serviceConfig = {
            User = "vllm";
            Group = "vllm";
            LimitMEMLOCK = "infinity";
            Restart = "on-failure";
            RestartSec = 10;
            TimeoutStartSec = "infinity";
            ExecStart = lib.escapeShellArgs ([
                (lib.getExe cfg.package)
                "serve"
                instance.model
                "--host"
                instance.host
                "--port"
                (toString instance.port)
                "--gpu-memory-utilization"
                (toString instance.gpuMemoryUtilization)
              ]
              ++ instance.extraArgs);
          };
        })
      cfg.instances;
  };
}
