# Offline Haskell: GHC with a library set, cabal, HLS and hoogle, the latter
# also served with full haddocks at http://hoogle.localhost.
{ pkgs, ... }:
let
  port = 8096;
  # offline, cabal has no hackage index and resolves only against the global
  # package db, so a library missing here has to be added here
  libraries =
    hp: with hp; [
      aeson
      async
      edit-distance
      hspec
      http-client
      http-client-tls
      http-types
      lens
      megaparsec
      optparse-applicative
      parallel
      pretty-simple
      QuickCheck
      random
      req
      split
      unordered-containers
      vector
    ];
in
{
  environment.systemPackages = [
    (pkgs.haskellPackages.ghcWithHoogle libraries)
    pkgs.cabal-install
    pkgs.haskell-language-server
  ];

  services.hoogle = {
    enable = true;
    packages = libraries;
    inherit port;
    home = "http://hoogle.localhost";
  };

  services.nginx = {
    enable = true;
    virtualHosts."hoogle.localhost" = {
      listen = [
        {
          addr = "127.0.0.1";
          port = 80;
        }
      ];
      locations."/".proxyPass = "http://127.0.0.1:${toString port}";
    };
  };
}
