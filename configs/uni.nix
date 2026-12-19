{
  config,
  lib,
  pkgs,
  ...
}:
let
  username = "meinhak99";
  run0 = lib.getExe' config.systemd.package "run0";
  dash = lib.getExe' pkgs.dash "dash";
  huVpn =
    name: realm:
    pkgs.writers.writeDashBin name ''
      # the password is read as root, so it stays out of run0's unit description
      exec ${run0} ${dash} -c 'exec "$0" --config="$1" --password="$(cat "$2")"' \
        ${lib.getExe pkgs.openfortivpn} \
        ${pkgs.writeText "hu-berlin-${realm}.config" ''
          host = forti-ssl.vpn.hu-berlin.de
          port = 443
          username = slfletos@${realm}
        ''} \
        ${config.age.secrets.email-password-letos.path}
    '';
in
{
  home-manager.users.me = {
    programs.ssh = {
      settings = {
        fu-berlin = {
          user = username;
          hostname = "login.zedat.fu-berlin.de";
        };
      };
    };
  };

  niveum.mail.users.me.accounts = {
    letos = {
      address = "letos.sprachlit@hu-berlin.de";
      realName = "Leseabend der toten Sprachen";
      userName = "slfletos";
      passwordCommand = "${pkgs.coreutils}/bin/cat ${config.age.secrets.email-password-letos.path}";
      imap.host = "mailbox.cms.hu-berlin.de";
      smtp = {
        host = "mailhost.cms.hu-berlin.de";
        port = 25;
        starttls = true;
      };
    };
    fu = {
      address = "kieran.meinhardt@fu-berlin.de";
      aliases = [ "${username}@fu-berlin.de" ];
      userName = username;
      passwordCommand = "${pkgs.coreutils}/bin/cat ${config.age.secrets.email-password-meinhak99.path}";
      imap.host = "mail.zedat.fu-berlin.de";
      smtp.host = "mail.zedat.fu-berlin.de";
      folders = {
        drafts = "Entwürfe";
        sent = "Gesendet";
      };
      aerc.pgp-key-id = pkgs.lib.niveum.kieran.pgpFingerprint;
      aerc.pgp-auto-sign = "true";
    };
  };

  age.secrets = {
    email-password-meinhak99 = {
      file = ../secrets/email-password-meinhak99.age;
      owner = config.users.users.me.name;
      group = config.users.users.me.group;
      mode = "400";
    };
    email-password-letos = {
      file = ../secrets/email-password-letos.age;
      owner = config.users.users.me.name;
      group = config.users.users.me.group;
      mode = "400";
    };
  };

  environment.systemPackages = [
    (huVpn "hu-vpn-split" "split_tunnel")
    (huVpn "hu-vpn-full" "tunnel_all")
    (pkgs.writers.writeDashBin "fu-vpn" ''
      if [ "$(${pkgs.wirelesstools}/bin/iwgetid --raw)" = eduroam ]; then
        echo "on eduroam, no vpn needed" >&2
        exit 0
      fi
      # saml login runs in the user's browser; only the tunnel needs root
      eval "$(${lib.getExe pkgs.openconnect} --useragent=AnyConnect --authenticate \
        --external-browser=${lib.getExe' pkgs.xdg-utils "xdg-open"} vpn.fu-berlin.de)"
      [ -n "$COOKIE" ] || exit 1
      # a piped stdin would put run0 in pipe mode, where ctrl-c leaves openconnect running
      cookie=$(mktemp)
      trap 'rm -f "$cookie"' EXIT
      printf '%s\n' "$COOKIE" > "$cookie"
      ${run0} ${dash} -c \
        'exec "$0" --useragent=AnyConnect --cookie-on-stdin --servercert "$1" --resolve "$2" "$3" < "$4"' \
        ${lib.getExe pkgs.openconnect} "$FINGERPRINT" "$RESOLVE" "$CONNECT_URL" "$cookie"
    '')
  ];
}
