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
  from = "${pkgs.lib.niveum.kieran.name} <${address}>";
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
    openFirewall = true;
    users.me = {
      configFile = config.age.secrets.sneakernet.path;
      mail.${address} = "${maildir}/sneakermail/INBOX";
      news = {
        maildir = "${maildir}/sneakernews";
        subscriptions."*" = "";
      };
    };
  };

  niveum.mail.users.me.aerc.accounts = {
    sneakermail = {
      inherit from;
      realName = "kieran";
      source = "maildir://${maildir}/sneakermail";
      outgoing = lib.getExe' package "snsendmail";
      copy-to = "Sent";
    };
    sneakernews = {
      inherit from;
      realName = "kieran";
      source = "maildir://${maildir}/sneakernews";
      outgoing = lib.getExe' package "snpostnews";
    };
  };
}
