{ pkgs, lib, ... }:
let
  systemctl = "${lib.getExe' pkgs.systemd "systemctl"} --user";
  signal = 8;

  lid = pkgs.writers.writeDashBin "lid" ''
    set -e
    case "''${1-toggle}" in
      ignore) ${systemctl} start lid-ignore ;;
      obey) ${systemctl} stop lid-ignore ;;
      toggle)
        if ${systemctl} --quiet is-active lid-ignore
        then ${systemctl} stop lid-ignore
        else ${systemctl} start lid-ignore
        fi
        ;;
      status) ;;
      *)
        echo "usage: lid [ignore|obey|toggle|status]" >&2
        exit 1
        ;;
    esac
    # refreshes the bar module; -x spares waybar's own scripts, which the signal would kill
    ${lib.getExe' pkgs.procps "pkill"} -RTMIN+${toString signal} -x waybar || true
    if ${systemctl} --quiet is-active lid-ignore
    then echo "lid ignored"
    else echo "lid obeyed"
    fi
  '';

  # empty text hides the module, so it only shows while the lid is ignored
  barStatus = pkgs.writers.writeDash "lid-bar" ''
    if ${systemctl} --quiet is-active lid-ignore
    then echo '{"text":"&#xf109;","tooltip":"lid ignored, click to obey","class":"ignored"}'
    else echo '{"text":""}'
    fi
  '';
in
{
  environment.systemPackages = [ lid ];

  # logind leaves the lid alone while this holds the lock, and takes over again when it
  # stops, so logging out or rebooting cannot leave the lid ignored
  systemd.user.services.lid-ignore = {
    description = "ignore the lid switch";
    serviceConfig = {
      ExecStart = "${lib.getExe' pkgs.systemd "systemd-inhibit"} --what=handle-lid-switch --why=lid ${lib.getExe' pkgs.coreutils "sleep"} infinity";
    };
  };

  niphas.bar.settings = {
    # restates niphas' list, since a list cannot be merged into its default
    modules-right = [
      "niri/language"
      "tray"
      "cpu"
      "memory"
      "disk"
      "custom/lid"
      "idle_inhibitor"
      "power-profiles-daemon"
      "pulseaudio"
      "bluetooth"
      "network"
      "battery"
    ];
    "custom/lid" = {
      exec = barStatus;
      return-type = "json";
      inherit signal;
      # for starts and stops that bypass the wrapper
      interval = 60;
      on-click = "${lib.getExe lid} obey";
    };
  };
  # at niphas' own priority, so it is appended to its stylesheet instead of replacing it
  niphas.bar.style = lib.mkDefault ''
    #custom-lid {
      padding: 0 8px;
    }
  '';
}
