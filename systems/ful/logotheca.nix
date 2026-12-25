{ pkgs, ... }:
let
  root = "/var/www/logotheca";
in
{
  services.nginx = {
    enable = true;
    additionalModules = [ pkgs.nginxModules.njs ];
    virtualHosts."logotheca.${pkgs.lib.niveum.domain}" = {
      forceSSL = true;
      enableACME = true;
      inherit root;
      # parsing quotes.json takes too long to do per request, so it is read on start and reload
      locations."= /random.json".extraConfig = ''
        js_import quote from ${./logotheca.js};
        js_preload_object logotheca from ${root}/quotes.json;
        js_content quote.random;
      '';
    };
  };
}
