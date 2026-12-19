{
  config,
  lib,
  pkgs,
  self,
  ...
}:
let
  # shared by every desktop; the sneakernet secret holds both keys
  publicKey = "vggwa4fcyah4gm4pbpffb06z5t6yzz75k9jnepxs942h90rz5bt0";
  address = "kieran@${publicKey}.alt";
  from = "kieran <${address}>";
  inherit (config.niveum.mail.users.me) maildir;
  inherit (config.services.sneakernet) package;
in
{
  imports = [ self.inputs.sneakernet-nix.nixosModules.default ];

  age.secrets.sneakernet = {
    file = ../secrets/sneakernet.age;
    owner = config.users.users.me.name;
    group = config.users.users.me.group;
    mode = "400";
  };

  services.sneakernet = {
    enable = true;
    users.me = {
      configFile = config.age.secrets.sneakernet.path;
      mail.${address} = "${maildir}/sneakermail/INBOX";
      news = {
        maildir = "${maildir}/sneakernews";
        subscriptions."*" = "";
      };
    };
  };

  # sneakerd binds every interface; openFirewall would expose it to any network
  networking.firewall =
    let
      rule =
        cmd: source: proto:
        "${cmd} -A nixos-fw -s ${source} -p ${proto} --dport 44918 -j nixos-fw-accept";
      rules =
        lib.concatMap
          (proto: [
            (rule "iptables" "10.0.0.0/8" proto)
            (rule "iptables" "172.16.0.0/12" proto)
            (rule "iptables" "192.168.0.0/16" proto)
            (rule "ip6tables" "fe80::/10" proto)
            (rule "ip6tables" "fc00::/7" proto)
          ])
          [
            "tcp"
            "udp"
          ];
    in
    {
      extraCommands = lib.concatStringsSep "\n" rules;
      extraStopCommands = lib.concatStringsSep "\n" (
        map (r: "${lib.replaceStrings [ "-A" ] [ "-D" ] r} || true") rules
      );
    };

  # sneakerd makes a maildir only on first delivery; aerc refuses a missing one
  systemd.user.tmpfiles.users.me.rules = map (dir: "d ${maildir}/${dir} 0700 - - -") (
    [ "sneakernews" ]
    ++
      lib.concatMap
        (folder: [
          "sneakermail/${folder}/cur"
          "sneakermail/${folder}/new"
          "sneakermail/${folder}/tmp"
        ])
        [
          "INBOX"
          "Sent"
        ]
  );

  niveum.mail.users.me.aerc.accounts = {
    sneakermail = {
      inherit from;
      source = "maildir://${maildir}/sneakermail";
      outgoing = lib.getExe' package "snsendmail";
      copy-to = "Sent";
    };
    sneakernews = {
      inherit from;
      source = "maildir://${maildir}/sneakernews";
      outgoing = lib.getExe' package "snpostnews";
    };
  };
}
