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
        # base64 of its ssh_host_ed25519_key.pub
        publicHostKey = "c3NoLWVkMjU1MTkgQUFBQUMzTnphQzFsWkRJMU5URTVBQUFBSUI2VU10TlllOVRPRXcrSHRkTGQzM25KV01zOENRWVlwWi8xeEg0UnJQTzc=";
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
