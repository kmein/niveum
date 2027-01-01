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
  };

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
      }
      {
        hostName = "brockman.news";
        sshUser = "root";
        protocol = "ssh-ng";
        system = "aarch64-linux";
        maxJobs = 2;
        speedFactor = 2;
        inherit sshKey supportedFeatures;
      }
    ];
}
