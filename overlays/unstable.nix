# packages pulled from nixpkgs-unstable
{ nixpkgs-unstable }:
final: prev:
let
  unstablePkgs = import nixpkgs-unstable {
    inherit (prev.stdenv.hostPlatform) system;
    config = {
      allowUnfree = true;
      # zotero's gecko runtime, mozilla's binary of an eol esr; on stable it is compiled from source
      allowInsecurePredicate = pkg: prev.lib.getName pkg == "firefox-esr-140-bin-unwrapped";
    };
  };
in
{
  inherit (unstablePkgs)
    spotify
    niri
    zotero
    ;
  # inference only: training and japanese would pull in torch and dictionaries worth gigabytes
  piper-tts =
    (unstablePkgs.piper-tts.override {
      withTrain = false;
      withJapanese = false;
      # russian honours stress marks (U+0301) only since 2026-03
      espeak-ng = unstablePkgs.espeak-ng.overrideAttrs {
        version = "1.52.0.1-unstable-2026-11-19";
        src = unstablePkgs.fetchFromGitHub {
          owner = "espeak-ng";
          repo = "espeak-ng";
          rev = "ee9fa7cc4704d683020526f47a9655f14c8d5f4c";
          hash = "sha256-9loaRX8pzaJrKAJ8e3BipCVOSWmH9zybB643o6uyQ4I=";
        };
        # upstream has the others; the mbrola one is moot, piper builds without mbrola
        patches = [ ];
      };
    }).overridePythonAttrs
      {
        # piper.train imports torch
        pythonImportsCheck = [
          "piper"
          "piper.tashkeel"
          "piper.hebrew"
        ];
      };
  # hebrew voices need piper 1.5; its http server runs as a module, so with the python it was built for
  piper-tts-python = unstablePkgs.python3.withPackages (ps: [ (ps.toPythonModule final.piper-tts) ]);
}
