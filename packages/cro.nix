{
  lib,
  coreutils,
  chromium,
  writers,
}:
let
  # a platform per launch, with the real major version so the Client Hints
  # and the reduced ua string agree on it
  randomUserAgent = writers.writeDash "cro-user-agent" ''
    case $(${coreutils}/bin/shuf -i 0-2 -n 1) in
      0) platform="Windows NT 10.0; Win64; x64" ;;
      1) platform="Macintosh; Intel Mac OS X 10_15_7" ;;
      2) platform="X11; Linux x86_64" ;;
    esac
    echo "Mozilla/5.0 ($platform) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/${lib.versions.major chromium.version}.0.0.0 Safari/537.36"
  '';
in
chromium.override {
  commandLineArgs = [
    "--disable-sync"
    "--no-default-browser-check"
    "--no-first-run"
    "--user-data-dir=$(${coreutils}/bin/mktemp -p $XDG_RUNTIME_DIR -d chromium-XXXXXX)"
    "--incognito"
    ''"--user-agent=$(${randomUserAgent})"''
  ];
}
