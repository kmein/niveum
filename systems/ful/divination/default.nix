{ pkgs, ... }:
let
  tarotDomain = "tarot.${pkgs.lib.niveum.domain}";
  ichingDomain = "iching.${pkgs.lib.niveum.domain}";
  tarotFiles = pkgs.fetchzip {
    url = "https://c.krebsco.de/tarot.zip";
    sha256 = "0jl5vdwlj17pqp94yj02xgsb1gyvs9i08m83kac0jdnhfjl2f75a";
    stripRoot = false;
  };
  tarotKey = builtins.fetchurl {
    url = "http://c.krebsco.de/tarot.pdf";
    sha256 = "1n2m53kjg2vj9dbr70b9jrsbqwdfrcb48l4wswn21549fi24g6dx";
  };
  # rotated once here instead of on every draw
  tarotCards = pkgs.runCommand "tarot-cards" { nativeBuildInputs = [ pkgs.imagemagick ]; } ''
    mkdir $out
    for card in ${tarotFiles}/*.jpg; do
      name=$(basename "$card" .jpg)
      ln -s "$card" "$out/$name.jpg"
      magick "$card" -rotate 180 "$out/$name-reversed.jpg"
    done
  '';
in
{
  services.nginx.additionalModules = [ pkgs.nginxModules.njs ];

  services.nginx.virtualHosts.${ichingDomain} = {
    enableACME = true;
    forceSSL = true;
    locations."/".extraConfig = ''
      js_import iching from ${./iching.js};
      js_content iching.hexagram;
    '';
  };

  services.nginx.virtualHosts.${tarotDomain} = {
    enableACME = true;
    forceSSL = true;
    locations = {
      "/".extraConfig = ''
        set $tarot_cards ${tarotCards};
        js_import tarot from ${./tarot.js};
        js_content tarot.draw;
      '';
      "/cards/" = {
        alias = "${tarotCards}/";
        extraConfig = ''
          internal;
          # every reload of / draws anew
          expires -1;
        '';
      };
      "/files/" = {
        root = pkgs.linkFarm "tarot" [
          {
            name = "files/key.pdf";
            path = tarotKey;
          }
          {
            name = "files/cards";
            path = tarotFiles;
          }
        ];
        extraConfig = ''
          autoindex on;
          charset UTF-8;
        '';
      };
    };
  };
}
