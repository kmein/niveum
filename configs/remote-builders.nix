{
  # the daemon's ssh runs as root and reads these too, so buildMachines needs no publicHostKey
  programs.ssh.knownHosts = {
    # what its sshd presents: the first HostKey, /var/src/secrets/ssh.id_ed25519, not /etc/ssh's
    hotdog = {
      hostNames = [ "hotdog.r" ];
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAICxFkBln23wUxt4RhIHE3GvdKeBpJbjn++6maupHqUHp";
    };
    brockman = {
      hostNames = [ "brockman.news" ];
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIK0zZ8pDZtlKSlAfrr8xN2978z5Nj1JhnLm1X6i/nCT0";
    };
    # kartei records a different, stale key; this is what its sshd presents
    ponte = {
      hostNames = [ "ponte.r" ];
      publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDFy0dKGIweBec50PzwH7wYF391sUJA3ekOth3Z86qFq";
    };
  };

  nix.distributedBuilds = true;
  # builders fetch from the cache themselves instead of through the laptop's uplink
  nix.settings.builders-use-substitutes = true;

  nix.buildMachines =
    let
      # the daemon runs as root, which has no key of its own; the host key is in machines.nix
      sshKey = "/etc/ssh/ssh_host_ed25519_key";
      # none has /dev/kvm (hotdog is an nspawn container, the others vms without nested
      # virtualisation), so kvm and nixos-test builds stay on the laptop
    in
    [
      {
        hostName = "hotdog.r";
        sshUser = "root";
        protocol = "ssh-ng";
        system = "x86_64-linux";
        maxJobs = 4;
        speedFactor = 4;
        # a busy shared machine, no place for benchmarks
        supportedFeatures = [ "big-parallel" ];
        inherit sshKey;
      }
      {
        hostName = "brockman.news";
        sshUser = "root";
        protocol = "ssh-ng";
        system = "aarch64-linux";
        maxJobs = 2;
        speedFactor = 2;
        supportedFeatures = [
          "benchmark"
          "big-parallel"
          "gccarch-armv8-a"
        ];
        inherit sshKey;
      }
      {
        # small aarch64 fallback, reachable over retiolum when brockman is not;
        # krebs-managed, so its root keys (incl. the laptop host keys) live in
        # stockholm, not here
        hostName = "ponte.r";
        sshUser = "root";
        protocol = "ssh-ng";
        system = "aarch64-linux";
        maxJobs = 1;
        speedFactor = 1;
        # big-parallel on two cores still beats emulating aarch64 on the laptop
        supportedFeatures = [
          "benchmark"
          "big-parallel"
          "gccarch-armv8-a"
        ];
        inherit sshKey;
      }
    ];
}
