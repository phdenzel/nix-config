# NVIDIA DGX Dashboard: GPU and memory monitoring on http://localhost:<port>.
{
  config,
  lib,
  pkgs,
  ...
}: let
  cfg = config.services.dgx-dashboard;
  # The binaries and their D-Bus policy hardcode these names and paths.
  user = "dgx-dashboard-service-user";
  group = "dgx-dashboard-service-group";
  adminDir = "/opt/nvidia/dgx-dashboard";
  serviceDir = "/opt/nvidia/dgx-dashboard-service";
  denyHostnameChange = pkgs.writeTextDir "share/dbus-1/system.d/dgx-dashboard-deny-hostname.conf" ''
    <!DOCTYPE busconfig PUBLIC "-//freedesktop//DTD D-BUS Bus Configuration 1.0//EN"
      "http://www.freedesktop.org/standards/dbus/1.0/busconfig.dtd">
    <busconfig>
      <policy context="mandatory">
        <deny send_destination="com.nvidia.dgx.dashboard.admin1"
              send_interface="com.nvidia.dgx.dashboard.admin1"
              send_member="ChangeHostnameAndReboot"/>
      </policy>
    </busconfig>
  '';
in {
  options.services.dgx-dashboard = {
    enable = lib.mkEnableOption "NVIDIA DGX Dashboard";
    package = lib.mkPackageOption pkgs "dgx-dashboard" {};
    port = lib.mkOption {
      description = "Port the dashboard listens on.";
      type = lib.types.port;
      default = 11000;
    };
    settings = lib.mkOption {
      description = "Administrator policy written to settings.json.";
      type = (pkgs.formats.json {}).type;
      default = {
        update.enabled = false;
        wifiAssistant.enabled = false;
      };
    };
  };

  config = lib.mkIf cfg.enable {
    users.users.${user} = {
      isSystemUser = true;
      inherit group;
    };
    users.groups.${group} = {};

    services.dbus.packages = [cfg.package denyHostnameChange];

    systemd.tmpfiles.settings."10-dgx-dashboard" = {
      ${adminDir}.d.mode = "0755";
      "${adminDir}/settings.json"."f+" = {
        mode = "0644";
        argument = builtins.toJSON cfg.settings;
      };
      ${serviceDir}.d = {
        mode = "0755";
        inherit user group;
      };
      "${serviceDir}/jupyterlab_ports.yaml".f = {
        mode = "0644";
        inherit user group;
      };
    };

    systemd.services.dgx-dashboard-admin = {
      description = "NVIDIA DGX Dashboard Admin Service";
      wantedBy = ["multi-user.target"];
      wants = ["NetworkManager.service"];
      after = ["NetworkManager.service"];
      path = [
        config.hardware.nvidia.package.bin
        pkgs.networkmanager
        pkgs.python3
      ];
      serviceConfig = {
        Type = "dbus";
        BusName = "com.nvidia.dgx.dashboard.admin1";
        ExecStart = lib.getExe' cfg.package "dashboard-admin";
        Restart = "always";
        RestartSec = 5;
      };
    };

    systemd.services.dgx-dashboard = {
      description = "NVIDIA DGX Dashboard Service";
      wantedBy = ["multi-user.target"];
      after = ["dgx-dashboard-admin.service"];
      wants = ["dgx-dashboard-admin.service"];
      path = [config.hardware.nvidia.package.bin];
      serviceConfig = {
        User = user;
        Group = group;
        ExecStart = "${lib.getExe' cfg.package "dashboard-service"} -port ${toString cfg.port} serve";
        Restart = "always";
        RestartSec = 5;
      };
    };
  };
}
