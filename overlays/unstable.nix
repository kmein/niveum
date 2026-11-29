# packages pulled from nixpkgs-unstable
{ nixpkgs-unstable }:
final: prev:
let
  unstablePkgs = import nixpkgs-unstable {
    inherit (prev.stdenv.hostPlatform) system;
    config = {
      allowUnfree = true;
    };
  };
in
{
  inherit (unstablePkgs)
    spotify
    niri
    ;
  # inference only: training and japanese would pull in torch and dictionaries worth gigabytes
  piper-tts =
    (unstablePkgs.piper-tts.override {
      withTrain = false;
      withJapanese = false;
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
