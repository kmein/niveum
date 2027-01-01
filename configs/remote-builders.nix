{
  nix.distributedBuilds = true;
  # builders fetch from the cache themselves instead of through the laptop's uplink
  nix.settings.builders-use-substitutes = true;

  nix.buildMachines =
    let
      # the daemon runs as root, which has no key of its own; the host key is in machines.nix
      sshKey = "/etc/ssh/ssh_host_ed25519_key";
      supportedFeatures = [
        "nixos-test"
        "benchmark"
        "big-parallel"
        "kvm"
      ];
    in
    [
      {
        hostName = "hotdog.r";
        sshUser = "root";
        protocol = "ssh-ng";
        system = "x86_64-linux";
        maxJobs = 4;
        speedFactor = 4;
        inherit sshKey supportedFeatures;
        # base64 of the key its sshd presents (ssh-keyscan), not /etc/ssh's
        publicHostKey = "c3NoLWVkMjU1MTkgQUFBQUMzTnphQzFsWkRJMU5URTVBQUFBSUN4RmtCbG4yM3dVeHQ0UmhJSEUzR3ZkS2VCcEpiam4rKzZtYXVwSHFVSHA=";
      }
      {
        hostName = "brockman.news";
        sshUser = "root";
        protocol = "ssh-ng";
        system = "aarch64-linux";
        maxJobs = 2;
        speedFactor = 2;
        inherit sshKey supportedFeatures;
        publicHostKey = "c3NoLWVkMjU1MTkgQUFBQUMzTnphQzFsWkRJMU5URTVBQUFBSUswelo4cERadGxLU2xBZnJyOHhOMjk3OHo1TmoxSmhuTG0xWDZpL25DVDA=";
      }
    ];
}
