# Single registry of local packages.
#
# The default overlay (overlays/packages.nix) merges this map into pkgs, and
# the flake's `packages` output exports exactly these names — add a package
# here and it is registered everywhere.
pkgs: {
  # callPackage takes arguments from the final set, which this passage shadows
  passage = pkgs.callPackage ./passage { inherit (pkgs) passage; };

  # packaged from .bin/
  two56color = pkgs.callPackage ./256color.nix { };
  avesta = pkgs.callPackage ./avesta.nix { };
  fix-sd = pkgs.callPackage ./fix-sd.nix { };
  mushakkil = pkgs.callPackage ./mushakkil.nix { };
  readme = pkgs.callPackage ./readme.nix { };

  auc = pkgs.callPackage ./auc.nix { };
  kiwix-update = pkgs.callPackage ./kiwix-update.nix { };
  rfc-zim = pkgs.callPackage ./rfc-zim.nix { };
  dawn-editor = pkgs.callPackage ./dawn-editor.nix { };
  text2pdf = pkgs.callPackage ./text2pdf.nix { }; # TODO upstream
  wttr = pkgs.callPackage ./wttr.nix { }; # TODO upstream
  jsesh = pkgs.callPackage ./jsesh.nix { }; # TODO upstream
  trans = pkgs.callPackage ./trans.nix { }; # TODO upstream
  stag = pkgs.callPackage ./stag.nix { }; # TODO upstream
  morris = pkgs.callPackage ./morris.nix { };
  chromium-anon = pkgs.callPackage ./chromium-anon.nix { };
  exodus = pkgs.callPackage ./exodus.nix { };
  focus = pkgs.callPackage ./focus { };
  grade-closure-diff = pkgs.callPackage ./grade-closure-diff.nix { };
  gpod-utils = pkgs.callPackage ./gpod-utils { };

  # krebs
  cyberlocker-tools = pkgs.callPackage ./cyberlocker-tools.nix { };
  hc = pkgs.callPackage ./hc.nix { };
  ircsink = pkgs.callPackage ./ircsink.nix { };
  pls = pkgs.callPackage ./pls.nix { };
  radio-news = pkgs.callPackage ./radio-news { };
  untilport = pkgs.callPackage ./untilport.nix { };

  # my packages
  abroad = pkgs.callPackage ./abroad.nix { };
  archive-org-downloader = pkgs.callPackage ./archive-org-downloader { };
  betacode = pkgs.callPackage ./betacode.nix { };
  bring-out-the-gimp = pkgs.callPackage ./bring-out-the-gimp.nix { };
  closest = pkgs.callPackage ./closest { };
  depp = pkgs.callPackage ./depp.nix { };
  emailmenu = pkgs.callPackage ./emailmenu.nix { };
  gfs-fonts = pkgs.callPackage ./gfs-fonts.nix { };
  heuretes = pkgs.callPackage ./heuretes.nix { };
  image-convert-favicon = pkgs.callPackage ./image-convert-favicon.nix { };
  image-convert-tolino = pkgs.callPackage ./image-convert-tolino.nix { };
  ipa = pkgs.writers.writePython3Bin "ipa" { flakeIgnore = [ "E501" ]; } ./ipa.py;
  kirciuoklis = pkgs.callPackage ./kirciuoklis.nix { };
  kpaste = pkgs.callPackage ./kpaste.nix { };
  literature-quote = pkgs.callPackage ./literature-quote.nix { };
  man-pdf = pkgs.callPackage ./man-pdf.nix { };
  manual-sort = pkgs.callPackage ./manual-sort.nix { };
  miniflux-podcasts = pkgs.callPackage ./miniflux-podcasts { };
  new-mac = pkgs.callPackage ./new-mac.nix { };
  noise-waves = pkgs.callPackage ./noise-waves.nix { };
  notemenu = pkgs.callPackage ./notemenu.nix { };
  rofi-passage = pkgs.callPackage ./rofi-passage.nix { };
  rofi-files = pkgs.callPackage ./rofi-files.nix { };
  obsidian-vim = pkgs.callPackage ./obsidian-vim.nix { };
  vim-typewriter = pkgs.callPackage ./vim-typewriter.nix { };
  vimacs = pkgs.callPackage ./vimacs.nix { };
  qrpaste = pkgs.callPackage ./qrpaste.nix { };
  scanned = pkgs.callPackage ./scanned.nix { };
  sdcv-dictionaries = pkgs.callPackage ./sdcv-dictionaries.nix { };
  stardict-tools = pkgs.callPackage ./stardict-tools.nix { };
  tocharian-font = pkgs.callPackage ./tocharian-font.nix { };
  ttspaste = pkgs.callPackage ./ttspaste.nix { };
  niveum-ssh = pkgs.callPackage ./niveum-ssh.nix { };
  niveum-proxy = pkgs.callPackage ./niveum-proxy.nix { };
  try-connect = pkgs.callPackage ./try-connect.nix { };
  unicodmenu = pkgs.callPackage ./unicodmenu.nix { };
  vodafone-calllog = pkgs.callPackage ./vodafone-calllog { };
  vorlesen = pkgs.callPackage ./vorlesen.nix { };
  klem = pkgs.callPackage ./klem { };
  radiorec = pkgs.callPackage ./radiorec.nix { };
  yt-dlp-master = pkgs.callPackage ./yt-dlp-master.nix { };
}
