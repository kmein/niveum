{
  config,
  pkgs,
  ...
}:
let
  worldradio = pkgs.callPackage ../packages/worldradio.nix { };

  # syrinx ships mpv-radio and mpv-tuner; this is the same one-liner with cro
  # as the player, which syrinx has no reason to know about.
  cro-radio = pkgs.writeShellApplication {
    name = "cro-radio";
    runtimeInputs = [
      pkgs.cro
      pkgs.streams
    ];
    text = ''exec cro "$(streams pick "$@")"'';
  };

  # zotero.org/styles serves the latest revision, which breaks the hash
  # whenever a style changes; pin to a commit of the CSL styles repository
  zoteroStyle =
    {
      name,
      sha256,
    }:
    {
      name = "${name}.csl";
      path = pkgs.fetchurl {
        url = "https://raw.githubusercontent.com/citation-style-language/styles/e98c3b8a5371ad571abcf2192b75dfdd392243f2/${name}.csl";
        inherit sha256;
      };
    };
  cslDirectory = pkgs.linkFarm "citation-styles" [
    (zoteroStyle {
      name = "chicago-author-date-de";
      sha256 = "sha256-BAIFsSKqvGm+GHUa5O9qmR18fiyMRv2Cq+bXdaXiH1Q=";
    })
    (zoteroStyle {
      name = "din-1505-2";
      sha256 = "sha256-1mL1Yu85fMLu6Oj2Ht8Oz5CxvetSVR0I2zQ1bUGith0=";
    })
    (zoteroStyle {
      name = "apa";
      sha256 = "sha256-ORfe9fyVGxBNZCFsM3MJYEI2i5cEuiacqDwU66uoifw=";
    })
  ];

  astrolog = pkgs.astrolog.overrideAttrs (old: {
    installPhase = ''
      ${old.installPhase}
      # set sensible defaults
      sed -i '
        /^-z /s/8:00W/1:00E/ # timezone
        /^-zl /s/122W19:59 47N36:35/13E22:42 52N27:42/ # default location
        /^-zj /s/"Current moment now"/Now/ # default name
        /^-zj /s/"Seattle, WA, USA"/Berlin/ # default location
        /^_k/s/_k/=k/ # use color
        /^_Yd/s/_Yd/=Yd/ # sensible date format
        /^_Yt/s/_Yt/=Yt/ # sensible time format
        /^_Yv/s/_Yv/=Yv/ # sensible length format
        /^:Xbw/s/:Xbw/:Xbn/ # set X11 bitmap format
        /^:I /s/80/120/ # wider text output
      ' $out/astrolog/astrolog.as
    '';
  });
in
{
  home-manager.users.me.home.file = {
    ".csl".source = cslDirectory;
    ".local/share/pandoc/csl".source = cslDirectory; # as of pandoc 2.11, it includes citeproc
    # comaps' search aborts without it; the package misses it until nixpkgs has comaps >= 2026.11.07.
    # the writable dir is searched first, so this avoids rebuilding comaps
    ".local/share/CoMaps/categories_brands.txt".source =
      pkgs.runCommand "categories_brands.txt" { } "cp ${pkgs.comaps.src}/data/categories_brands.txt $out";
  };

  environment.systemPackages = with pkgs; [
    (pkgs.writers.writeDashBin "amfora" ''
      ${pkgs.st}/bin/st -e ${pkgs.amfora}/bin/amfora
    '')
    # INTERNET
    telegram-desktop
    brave
    cro
    ferdium
    comaps # offline osm maps
    # FILE MANAGERS
    lf
    # MEDIA
    ffmpeg
    simplescreenrecorder
    imagemagick
    exiftool
    graphviz
    # SHELL
    genpass # generate passwords
    (pkgs.writers.writeDashBin "genpassphrase" ''${pkgs.genpass}/bin/genpass "$@" --passphrase | ${pkgs.gnused}/bin/sed 's/ /-/g;s/\(^\|-\)\([a-z]\)/\1\U\2/g;s/$/-'$(${pkgs.coreutils}/bin/date +%Y)'/' '')
    gcc
    python3Packages.jsonschema # json validation
    pup # html toolkit
    xan # csv toolkit
    magic-wormhole-rs # file transfer
    # HARDWARE TOOLS
    gnome-disk-utility
    arandr # xrandr for noobs
    portfolio # personal finance overview
    audacity
    calibre
    foliate # epub reader
    electrum
    inkscape
    bring-out-the-gimp
    gthumb
    astrolog
    obsidian
    sis # systemd tui
    lemmeknow # identify strings
    aichat # chat with llms
    jbofihe # lojbanic software
    alejandra # nix formatter
    pdfgrep # search in pdf
    pdftk # pdf toolkit
    mupdf
    poppler-utils # pdf toolkit
    xournalpp # for annotating pdfs
    pdfpc # presenter console for pdf slides
    hc # print files as qr codes
    yt-dlp
    yt-dlp-master
    espeak
    rink # unit converter
    auc
    noise-waves
    stag
    polyglot
    qrpaste
    radiorec
    ttspaste
    vorlesen
    new-mac # get a new mac address
    scanned
    default-gateway
    vodafone-calllog
    kirciuoklis
    image-convert-favicon
    heuretes
    ipa # XSAMPA to IPA converter
    pls
    mpv-tv
    mpv-iptv
    betacode # ancient greek betacode to unicode converter
    jq-lsp
    booksplit
    dmenu-randr
    manual-sort
    wttr
    unicodmenu
    emailmenu
    notemenu
    closest
    trans
    # syrinx: sources print URLs, sinks play them
    streams # the radio catalogue
    podls # podcasts and long-form audio, with durations
    miniflux-podcasts # audio of starred miniflux entries
    epub-digest # starred miniflux entries and readeck bookmarks as an epub
    cast # a chromecast device
    raumfeld # the teufel zone
    dmajor # the flash mp3 player
    dvandva # {mpv,cast}-{radio,podcast}
    eureka # chromecast client
    cro-radio
    # kmein.slide
    termdown # countdown timer in terminal
    image-convert-tolino
    tag
    timer
    comma
    par
    qrencode

    pkgs.agenix
    pkgs.wetter
    pkgs.kuebelwagen

    (pkgs.writers.writeDashBin "worldradio" ''
      shuf ${worldradio} | ${pkgs.findutils}/bin/xargs ${pkgs.mpv}/bin/mpv --no-video
    '')

    niveum-ssh

    spotify
    playerctl

    #krebs
    pkgs.nur.repos.mic92.ircsink
    cyberlocker-tools
    kpaste

    (haskellPackages.ghcWithHoogle (hs: [
      hs.text
      hs.lens
      hs.bytestring
    ]))

    (python3.withPackages (py: [
      py.black
      py.ruff
      # py.python-language-server
      # py.pyls-mypy
      # py.pyls-black
      # py.pyls-isort
      py.flake8
      py.pygments
      py.schema
    ]))
    # python3Packages.poetry

    dhall-nix
    dhall-bash
    dhall-json
    dhall

    html-tidy
    deno # better node.js
    go
    texlive.combined.scheme-full
    latexrun
    (aspellWithDicts (dict: [
      dict.de
      dict.en
      dict.en-computers
    ]))
    # haskellPackages.pandoc-citeproc
    text2pdf
    lowdown
    glow # markdown to term
    libreoffice-qt6-fresh
    # gnumeric
    dia
    pandoc
    librsvg # pandoc depends on this to include SVG in documents
    # man-pandoc
    typst
    # proselint
    asciidoctor
    wordnet
    sdcv-dictionaries
    shellcheck

    # photography
    gphoto2
    darktable

    # xml
    saxonb_9_1
    libxml2
    zotero
  ];

  # syrinx's radio tools read the key from the environment rather than taking
  # it as a nix argument, so the secret is wired once here.
  environment.variables.DI_FM_KEY_FILE = config.age.secrets.di-fm-key.path;

  home-manager.users.me.xdg.configFile."pycodestyle".text = ''
    [pycodestyle]
    max-line-length = 110
  '';
}
