{ lib, pkgs }:
let
  machines = import ./machines.nix;

  # Generated on kabsa, but the private half was copied to fatteh and manakish
  # and outlives that host; it signs commits everywhere.
  signingKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIDyTnGhFq0Q+vghNhrqNrAyY+CsN7nNz8bPfiwIwNpjk";

  domain = "kmein.de";

  # nginx picks a vhost by the Host header alone, so a vhost meant for the
  # overlays but served on the public listeners needs these: `extraConfig =
  # nginxAllow ownAddresses;`. retiolum addresses rely on tinc dropping packets
  # whose source a peer does not own.
  nginxAllow = sources: lib.concatMapStrings (source: "allow ${source};\n") sources + "deny all;\n";
in
{
  # not systemd.tmpfiles.settings: user tmpfiles take only rules, and this
  # writes both, one rule per call, in tmpfiles.d's own field order
  tmpfilesConfig =
    {
      type,
      path,
      mode ? "-",
      user ? "-",
      group ? "-",
      age ? "-",
      argument ? "-",
    }:
    "${type} '${path}' ${mode} ${user} ${group} ${age} ${argument}";

  # backups go to the storagebox over sftp, one sub-account and password per
  # group: a compromised server can neither read nor delete the personal repository
  restic =
    let
      storagebox =
        user:
        let
          host = "${user}.your-storagebox.de";
        in
        {
          inherit host;
          repository = "sftp:${user}@${host}:restic";
          # restic starts ssh itself, so the storagebox's port and the key go here
          sftpCommand =
            keyFile:
            "sftp.command='ssh ${user}@${host} -p 23 -i ${keyFile} -o BatchMode=yes -o StrictHostKeyChecking=yes -s sftp'";
        };
      personal = storagebox "u359050-sub3";
      server = storagebox "u359050-sub4";
    in
    {
      repositories = { inherit personal server; };
      group = {
        fatteh = "personal";
        manakish = "personal";
        makanek = "server";
        ful = "server";
      };
      # the one host per repository that runs forget, prune and check
      maintainer = {
        personal = "fatteh";
        server = "makanek";
      };
      # pinned, so StrictHostKeyChecking has something to check against;
      # SHA256:XqONwb1S0zuj5A1CDxpOSuD2hnAArV1A3wKY7Z3sdgM, as Hetzner documents it
      knownHost = {
        hostNames = map (repository: "[${repository.host}]:23") [
          personal
          server
        ];
        publicKey = "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIICf9svRenC/PLKIL9nk6K/pxQgoiFC41wTNvoIncOxs";
      };
      pruneOpts = [
        "--keep-daily 7"
        "--keep-weekly 8"
        "--keep-monthly 12"
        "--keep-yearly unlimited"
        # the storagebox snapshots hold on to every file prune deletes, so rewriting
        # half-used packs would only store their data twice for ten weeks
        "--max-unused unlimited"
      ];
    };

  inherit domain;

  # node_exporter's textfile collector reads *.prom from here, for metrics that
  # come from a timer rather than an exporter
  textfileDirectory = "/var/lib/prometheus-node-exporter";

  firewall = {
    accept =
      {
        source,
        protocol,
        dport,
      }:
      "nixos-fw -s ${lib.escapeShellArg source} -p ${lib.escapeShellArg protocol} --dport ${lib.escapeShellArg (toString dport)} -j nixos-fw-accept";
    addRules = lib.concatMapStringsSep "\n" (rule: "iptables -A ${rule}");
    removeRules = lib.concatMapStringsSep "\n" (rule: "iptables -D ${rule} || true");
  };

  inherit nginxAllow;
  ownAddresses = [
    "127.0.0.1"
    "::1"
  ]
  ++ lib.concatMap (network: lib.catAttrs "ipv4" network ++ lib.catAttrs "ipv6" network) [
    (lib.catAttrs "retiolum" (lib.attrValues machines))
    (lib.catAttrs "hyprspace" (lib.attrValues machines))
  ];
  # served only over hyprspace: every peer resolves these to the serving host's hyprspace address
  hyprspaceNames = {
    makanek = map (sub: "${sub}.${domain}") [
      "ledger"
      "feed"
      "files"
      "prometheus"
      "alertmanager"
    ];
    ful = map (sub: "${sub}.${domain}") [
      "read"
      "pocket"
      "names"
    ];
  };
  # vhost extraConfig for the names above. ful runs strangers' code, so it is a
  # peer but gets no access. hyprspace does not check a packet's source against
  # its sender, so ful can still forge one, but blindly: replies go to the owner.
  # ipv6 only, since tailscale (on fatteh) drops 100.64.0.0/10 off its own interface
  hyprspaceOnly = nginxAllow (
    [
      "127.0.0.1"
      "::1"
    ]
    ++ lib.mapAttrsToList (_: m: m.hyprspace.ipv6) (
      lib.filterAttrs (name: m: m.hyprspace or { } ? ipv6 && name != "ful") machines
    )
  );
  retiolumNetwork = [
    "10.243.0.0/16"
    "42:0::/32"
  ];

  serveHtml = file: pkgs: ''
    default_type "text/html";
    root ${
      pkgs.linkFarm "www" [
        {
          name = "index.html";
          path = file;
        }
      ]
    };
    index index.html;
  '';

  # Sandbox for a systemd service that talks to the network and touches nothing
  # else: `serviceConfig = pkgs.lib.niveum.hardening // { ... }`, then loosen
  # what the service needs. Everything is mkDefault, so plain definitions win,
  # including those of the NixOS module the service comes from.
  # Check with `systemd-analyze security <unit>`; a denied syscall shows up in
  # the journal as EPERM, a read-only path as EROFS.
  hardening = lib.mapAttrs (_: lib.mkDefault) {
    CapabilityBoundingSet = "";
    NoNewPrivileges = true;
    ProtectSystem = "strict";
    ProtectHome = true;
    PrivateTmp = true;
    PrivateDevices = true;
    ProtectKernelTunables = true;
    ProtectKernelModules = true;
    ProtectKernelLogs = true;
    ProtectControlGroups = true;
    ProtectClock = true;
    ProtectHostname = true;
    ProtectProc = "invisible";
    RestrictNamespaces = true;
    RestrictRealtime = true;
    RestrictSUIDSGID = true;
    LockPersonality = true;
    MemoryDenyWriteExecute = true; # breaks JITs: node, java
    RestrictAddressFamilies = [
      "AF_UNIX"
      "AF_INET"
      "AF_INET6"
    ];
    SystemCallArchitectures = "native";
    SystemCallFilter = [
      "@system-service"
      "~@privileged"
      "~@resources"
    ];
    SystemCallErrorNumber = "EPERM";
    UMask = "0077";
  };

  # ExecCondition for units that only talk to the internet: without a default
  # route a run is skipped instead of failing
  ifOnline = pkgs.writers.writeDash "if-online" ''
    [ -n "$(${lib.getExe' pkgs.iproute2 "ip"} route show default)$(${lib.getExe' pkgs.iproute2 "ip"} -6 route show default)" ]
  '';

  sshPort = 22022;

  retiolumAddresses = lib.mapAttrs (_: v: { inherit (v.retiolum) ipv4 ipv6; }) (
    lib.filterAttrs (_: v: v ? "retiolum") machines
  );
  externalNetwork = lib.mapAttrs (_: v: v.externalIp) (
    lib.filterAttrs (_: v: v ? "externalIp") machines
  );
  localAddresses = lib.mapAttrs (_: v: v.internalIp) (
    lib.filterAttrs (_: v: v ? "internalIp") machines
  );
  hyprspaceAddresses = lib.mapAttrs (_: v: v.hyprspace) (
    lib.filterAttrs (_: v: v ? "hyprspace") machines
  );
  torAddresses = lib.mapAttrs (_: v: v.torAddress) (
    lib.filterAttrs (_: v: v ? "torAddress") machines
  );
  # ipv6 only over hyprspace, as in hyprspaceOnly
  syncthingDevices = lib.mapAttrs (_: v: {
    id = v.syncthingId;
    addresses =
      lib.optional (v ? internalIp) "tcp://${v.internalIp}:22000"
      ++ lib.optional (v.hyprspace or { } ? ipv6) "tcp://[${v.hyprspace.ipv6}]:22000";
  }) (lib.filterAttrs (_: v: v ? "syncthingId") machines);

  machines = machines;

  kieran = {
    github = "kmein";
    email = "kmein@posteo.de";
    name = "Kierán Meinhardt";
    pronouns = builtins.concatStringsSep "/" [
      "er"
      "he"
      "is"
      "οὗτος"
      "هو"
      "ⲛ̄ⲧⲟϥ"
      "он"
      "han"
      "सः"
    ];
    inherit signingKey;
    pgpFingerprint = "9EDE82CC72A343A95266D0F444857074A3ACC8B7";
    sshKeys = [
      machines.fatteh.sshKey
      machines.manakish.sshKey
      signingKey
    ];
  };

  ignorePaths = [
    "*~"
    ".stack-work/"
    "__pycache__/"
    ".mypy_cache/"
    "*.py[co]"
    "*.o"
    "*.hi"
    "*.aux"
    "*.bbl"
    "*.bcf"
    "*.blg"
    "*.fdb_latexmk"
    "*.fls"
    "*.out"
    "*.run.xml"
    "*.toc"
    "*.bbl"
    "*.class"
    "*.dyn_hi"
    "*.dyn_o"
    "dist/"
    ".envrc"
    ".direnv/"
    "dist-newstyle/"
    ".history"
  ];
}
