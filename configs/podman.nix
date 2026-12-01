{
  virtualisation.podman.enable = true;

  # rootless kind needs every cgroup controller in the user's slice
  systemd.services."user@".serviceConfig.Delegate = "yes";

  # kind's nodes cannot load these from inside a user namespace
  boot.kernelModules = [
    "ip6_tables"
    "ip6table_nat"
    "ip_tables"
    "iptable_nat"
  ];
}
