{
  config,
  lib,
  pkgs,
  self,
  ...
}:
{
  # creates a "localhost" vhost serving /nginx_status, restricted to 127.0.0.1. a
  # hand-rolled vhost does not work: nginx picks the lexicographically first vhost
  # as the implicit default server for 0.0.0.0:80, so a request for Host "localhost"
  # lands wherever that happens to point (alertmanager.kmein.de on makanek)
  services.nginx.statusPage = true;

  services.prometheus = {
    exporters = {
      nginx = {
        enable = config.services.nginx.enable; # inert on hosts without nginx
        listenAddress = "[::]"; # *.h resolves to ipv6 only
        # scrapeUri defaults to http://localhost/nginx_status, which is what
        # statusPage serves
      };
      node = {
        enable = true;
        listenAddress = "[::]";
        enabledCollectors = [
          "conntrack"
          "diskstats"
          "entropy"
          "filefd"
          "filesystem"
          "loadavg"
          "mdadm"
          "meminfo"
          "netdev"
          "netstat"
          "stat"
          "time"
          "vmstat"
          "systemd"
          "logind"
          "interrupts"
          "ksmd"
        ];
        port = 9002;
        # the textfile collector is on by default but exports nothing without a
        # directory; this is where timers drop metrics an exporter cannot produce
        extraFlags = [ "--collector.textfile.directory=${pkgs.lib.niveum.textfileDirectory}" ];
      };
    };
  };

  # scraped from makanek over hyprspace, which carries only our own machines;
  # the scraper (makanek) scrapes itself over loopback
  networking.firewall.interfaces.hyprspace.allowedTCPPorts =
    lib.mkIf (!config.services.prometheus.enable)
      (
        [ config.services.prometheus.exporters.node.port ]
        ++ lib.optional config.services.nginx.enable config.services.prometheus.exporters.nginx.port
      );

  systemd.tmpfiles.rules = [
    (pkgs.lib.niveum.tmpfilesConfig {
      type = "d";
      path = pkgs.lib.niveum.textfileDirectory;
      mode = "0755";
      user = "root";
      group = "root";
    })
    # the age of the deployed nixpkgs, for NixpkgsOutOfDate; a store file, so it
    # only changes when nixpkgs does
    (pkgs.lib.niveum.tmpfilesConfig {
      type = "L+";
      path = "${pkgs.lib.niveum.textfileDirectory}/flake-inputs.prom";
      argument = pkgs.writeText "flake-inputs.prom" ''
        # HELP flake_input_last_modified When the deployed flake input was last modified.
        # TYPE flake_input_last_modified gauge
        flake_input_last_modified{input="nixpkgs"} ${toString self.inputs.nixpkgs.lastModified}
      '';
    })
  ];
}
