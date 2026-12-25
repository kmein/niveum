{
  config,
  lib,
  pkgs,
  ...
}:
let
  inherit (config.networking) hostName;
  sshPort = pkgs.lib.niveum.machines.${hostName}.sshPort;

  # sent before authentication, so to anyone who connects; a client without
  # the pinned key can compare the art with `ssh -o VisualHostKey=yes`
  banner = pkgs.runCommand "ssh-banner" { nativeBuildInputs = [ pkgs.openssh ]; } ''
    {
      cat <<'EOF'
    Private machine. If you are not its owner, please disconnect now.
    EOF
      ssh-keygen -lv -f ${pkgs.writeText "host-key.pub" "${pkgs.lib.niveum.machines.${hostName}.hostKey} ${hostName}"}
    } > $out
  '';

  # prints why a reboot is due, or nothing
  rebootRequired = pkgs.writers.writeDash "reboot-required" ''
    running=$(${lib.getExe' pkgs.coreutils "uname"} -r)
    installed=$(${lib.getExe' pkgs.coreutils "ls"} /run/current-system/kernel-modules/lib/modules)
    for file in kernel initrd kernel-modules; do
      if [ "$(${lib.getExe' pkgs.coreutils "readlink"} -f /run/booted-system/$file)" != "$(${lib.getExe' pkgs.coreutils "readlink"} -f /run/current-system/$file)" ]; then
        if [ "$running" = "$installed" ]; then
          echo "reboot: kernel $running, but the booted $file is not the current one"
        else
          echo "reboot: kernel $running is running, $installed is installed"
        fi
        break
      fi
    done
  '';

  # only what needs doing; silent when all is well
  todo = pkgs.writers.writeDash "motd-todo" ''
    ${lib.getExe' pkgs.systemd "systemctl"} --failed --no-legend --plain | while read -r unit _; do
      echo "failed: $unit"
    done
    ${rebootRequired}
    ${lib.getExe' pkgs.coreutils "df"} --local --output=pcent,target -x tmpfs -x devtmpfs -x efivarfs | while read -r used target; do
      if [ "''${used%\%}" -ge 90 ] 2>/dev/null; then
        echo "disk: $target is $used full"
      fi
    done
  '';
in
{
  programs.rust-motd = {
    enable = true;
    settings.banner = {
      color = "yellow";
      command = todo;
    };
  };

  # for RebootPending; the motd only tells whoever logs in
  systemd.services.reboot-required-metric =
    lib.mkIf config.services.prometheus.exporters.node.enable
      {
        startAt = "*:0/15";
        serviceConfig.Type = "oneshot";
        script = ''
          out=${pkgs.lib.niveum.textfileDirectory}/reboot-required.prom
          if [ -n "$(${rebootRequired})" ]; then required=1; else required=0; fi
          {
            echo "# HELP reboot_required 1 if the booted kernel, initrd or modules differ from the current system."
            echo "# TYPE reboot_required gauge"
            echo "reboot_required $required"
          } > "$out.tmp"
          mv "$out.tmp" "$out"
        '';
      };

  services.openssh = {
    enable = true;
    ports = [ sshPort ];
    # only declared keys: ~/.ssh is synced between the laptops, and anything
    # running as a user could otherwise grant itself a login
    authorizedKeysInHomedir = false;
    settings = {
      PasswordAuthentication = false;
      Banner = "${banner}";
      PrintLastLog = false;
      X11Forwarding = true;
      # sent by the desktops (configs/ssh.nix), for colours
      AcceptEnv = [ "COLORTERM" ];
    };
  };

  # since systemd 256 it starts sshd on AF_VSOCK in any vm with a vsock device,
  # outside every network namespace: https://www.openwall.com/lists/oss-security/2025/12/28/4
  systemd.generators.systemd-ssh-generator = "/dev/null";

  users.users.root.openssh.authorizedKeys.keys = pkgs.lib.niveum.kieran.sshKeys;

  # a way in where nothing else reaches the host; tor itself is configs/tor.nix
  services.tor.relay.onionServices = {
    "ssh" = {
      version = 3;
      map = [
        {
          port = sshPort;
          target.port = sshPort;
          target.addr = "127.0.0.1";
        }
      ];
    };
  };
}
