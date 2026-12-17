# code.kmein.de: bare repositories pushed over ssh, published through cgit
{
  config,
  lib,
  pkgs,
  ...
}:
let
  domain = "code.${pkgs.lib.niveum.domain}";
  privateDomain = "private.${domain}";
  root = config.users.users.git.home;
  # nginx again, behind anubis
  upstream = {
    addr = "127.0.0.1";
    port = 3000;
  };
  # listed: browsable and clonable by anyone. every other repository in `root` needs the password.
  # grouped by cgit section, which lists "" without a heading first, then the others by name
  public = {
    "" = {
      ashram = "आश्रमः 'hermitage' | living the GNU ascetic's life 🛕";
      pr-notifier = "get an email once your PR lands";
      sgraebbel = "multiplayer Scrabble in Gleam, htmx and SQLite";
      syrinx = "σῦριγξ 'pipe' | audio tools";
      to-hen = "τὸ ἕν 'the one' | Plotinian monorepo / working with the garage door up";
      typst-tex = "LaTeX's article class, reproduced in Typst to within 0.05pt";
      vibe = "natural language compiler and interpreter";
      leitner = "orthodox implementation of Leitner's spaced repetition";
      recht = "German law parser";
      sis = "k9s for systemd";
      flake-du = "show how much disk space each input of a nix flake takes";
      muzakd = "procedurally generated music in Euterpea, streamed endlessly";
      sneakernet-nix = "sneakernet, the LAN-and-feet message network, as Nix packages and a NixOS module";
    };
    "astrology tools" = {
      ephemeris-service = "astrology from the Swiss Ephemeris: service, CLI, tray";
      libswisseph-sys = "Swiss Ephemeris bindings for Rust, patched to build with GCC 14";
    };
    coptic = {
      coptic-ebooks = "epubs of coptic texts";
      coptic-scriptorium-nix = "coptic NLP tooling for Nix(OS)";
    };
    "epub tools" = {
      epub-digest = "epub digests of starred miniflux entries and readeck bookmarks, for an e-reader";
      man-epub = "epubs of man pages, vim help, info and nix manuals, for an e-reader";
    };
    nixos = {
      niphas = "νιφάς 'snowflake' | portable configuration";
      niveum = "NixOS configuration";
      nixos-nspawn-oci = "NixOS module running OCI images as systemd-nspawn machines, pulled with importctl";
      nsl = "NixOS Subsystem for Linux: other distributions as systemd-nspawn machines";
      panoptikon = "watch the world from NixOS";
      longhorn-linux = "NixOS XP";
      typewriter-os = "distraction-free typewriter live OS with persistence";
    };
  };
  repos = lib.concatMapAttrs (
    section:
    lib.mapAttrs (
      name: desc:
      {
        path = "${root}/${name}.git";
        desc =
          desc
          +
            lib.optionalString (mirrors ? ${name})
              " (mirror of ${lib.removePrefix "https://" mirrors.${name}})";
      }
      // lib.optionalAttrs (section != "") { inherit section; }
    )
  ) public;
  # pushed to github and fetched from there, the repository created on the first run
  mirrors = {
    niveum = "https://github.com/kmein/niveum";
    nsl = "https://github.com/kmein/nsl";
    recht = "https://github.com/kmein/recht";
    coptic-ebooks = "https://github.com/kmein/coptic-ebooks";
    leitner = "https://github.com/kmein/leitner";
  };
  # both cgit instances
  cgitSettings = {
    root-title = "ἐργαστήριον";
    # 80 by default, which cuts off the longer descriptions and the mirror note
    max-repodesc-length = 120;
    # the owner column would stay empty
    enable-index-owner = false;
    enable-index-links = true;
    repository-sort = "age";
    readme = [
      ":README.md"
      ":README"
    ];
    # only markdown and plain text: rst's include reads any file the git user can
    about-filter = toString (
      pkgs.writeShellScript "cgit-about" ''
        case "$1" in
        *.md | *.markdown | *.mdown | *.mkd) exec ${pkgs.cgit}/lib/cgit/filters/html-converters/md2html ;;
        *) exec ${pkgs.cgit}/lib/cgit/filters/html-converters/txt2html ;;
        esac
      ''
    );
    source-filter = "${pkgs.cgit}/lib/cgit/filters/syntax-highlighting.py";
  };
  # the challenge page as cgit.krebsco.de has it (hrm's modules/anubis-krebs.nix)
  krebsMascot = pkgs.fetchurl {
    url = "https://raw.githubusercontent.com/krebs/painload/25bb340f4d8d05bb3ab6792277951b77923e7010/cholerab/bling/krebs-v2.svg";
    hash = "sha256-KRaYLj3iNmd/yDlmAuvjpEIhAoBOL733tGbfDk95MNQ=";
  };
  # the mascot's own red
  krebsRed = "#E4002B";
in
{
  users.users.git = {
    isSystemUser = true;
    group = "git";
    home = "/var/lib/git";
    createHome = true;
    shell = "${pkgs.git}/bin/git-shell";
    openssh.authorizedKeys.keys = pkgs.lib.niveum.kieran.sshKeys;
  };
  users.groups.git = { };

  services.openssh.extraConfig = ''
    Match User git
      # git would print the banner on every push and fetch
      Banner none
  '';

  # git-shell runs nothing else: `ssh code.kmein.de repo-new <name>` creates a private repository
  systemd.tmpfiles.rules = [
    (pkgs.lib.niveum.tmpfilesConfig {
      type = "L+";
      path = "${root}/git-shell-commands";
      argument = pkgs.linkFarm "git-shell-commands" {
        repo-new = pkgs.writers.writeDash "repo-new" ''
          set -efu
          if [ $# -ne 1 ]; then
            echo "usage: repo-new <name>" >&2
            exit 1
          fi
          name=$1
          case $name in
            [!a-z0-9]* | *[!a-z0-9._-]* | *.git)
              echo "repo-new: $name: use [a-z0-9._-], starting with a letter or digit, without .git" >&2
              exit 1
              ;;
          esac
          repo=${root}/$name.git
          if [ -e "$repo" ]; then
            echo "repo-new: $name exists" >&2
            exit 1
          fi
          ${lib.getExe pkgs.git} init --quiet --bare --initial-branch=main "$repo"
          echo "${domain}:$name.git"
        '';
        # without it, git-shell-commands would also enable an interactive login
        no-interactive-login = pkgs.writers.writeDash "no-interactive-login" ''
          echo "${domain} only speaks git, and repo-new <name>" >&2
          exit 128
        '';
      };
    })
  ];

  services.restic.backups.niveum.paths = [ root ];

  systemd.services.git-mirror = {
    startAt = "hourly";
    wants = [ "network-online.target" ];
    after = [ "network-online.target" ];
    path = [ pkgs.git ];
    serviceConfig = {
      User = "git";
      Group = "git";
    };
    # one failing upstream must not keep the others from updating
    script = ''
      mirror() {
        repo=${root}/$1.git
        # upstream's default branch, so cgit and clones start on it; asking first also
        # keeps a mistyped url from leaving an empty repository behind
        head=$(git ls-remote --symref "$2" HEAD | sed -n 's|^ref: \(refs/heads/.*\)\tHEAD$|\1|p') &&
          [ -n "$head" ] &&
          { [ -d "$repo" ] || git init --quiet --bare "$repo"; } &&
          git -C "$repo" fetch --quiet --prune "$2" '+refs/heads/*:refs/heads/*' '+refs/tags/*:refs/tags/*' &&
          git -C "$repo" symbolic-ref HEAD "$head"
      }
      failed=0
      ${lib.concatStrings (
        lib.mapAttrsToList (name: url: ''
          mirror ${name} ${url} || { echo "${name}: mirroring ${url} failed" >&2; failed=1; }
        '') mirrors
      )}
      exit $failed
    '';
  };

  # public: what `public` lists, browsable and clonable by anyone
  services.cgit.code = {
    enable = true;
    nginx.virtualHost = "code-upstream";
    # the owner, so git's ownership check passes; the sandbox below makes it read-only
    user = "git";
    group = "git";
    inherit repos;
    # git-http-backend serves only the links the module makes from `repos`
    gitHttpBackend.checkExportOkFiles = false;
    settings = cgitSettings // {
      root-desc = "working with the garage door up";
      # the index's about tab; the .md name makes the about-filter render it as markdown
      root-readme = "${pkgs.writeText "about.md" ''
        > Im tieferen Bereich der Technik, dort, wo sie Bann wird, fesselt weniger das Ökonomische, ja nicht einmal der Machtcharakter, sondern ein spielerischer Zug. Es wird dann deutlich, daß wir in einem Spiel befangen sind, in einem Tanz des Geistes, den keine Rechenkunst erfaßt. Das Letzte an unserer Wissenschaft ist Ahnung, ist schicksalhafter Ruf, ist reine Figuration.
        >
        > — Ernst Jünger, *Gläserne Bienen*

        # Patches

        Send them by email to <${pkgs.lib.niveum.kieran.email}>,
        with the repository's name in the subject:

        ```sh
        git clone https://${domain}/<name>
        # commit your changes, then
        git format-patch --subject-prefix="PATCH <name>" origin/HEAD
        git send-email --to=${pkgs.lib.niveum.kieran.email} *.patch
        ```

        Repositories marked "mirror of github.com/…" are developed on GitHub:
        send pull requests there instead.
      ''}";
      clone-url = "https://${domain}/$CGIT_REPO_URL";
    };
  };

  # private: every repository in `root`, behind the code password
  services.cgit.private = {
    enable = true;
    nginx.virtualHost = privateDomain;
    user = "git";
    group = "git";
    scanPath = root;
    gitHttpBackend.checkExportOkFiles = false;
    settings = cgitSettings // {
      root-desc = "everything, public or not";
      # more than one page of repositories otherwise
      max-repo-count = 0;
      # <name>, not <name>.git, as on the public side
      remove-suffix = true;
      clone-url = "https://${privateDomain}/$CGIT_REPO_URL";
    };
  };

  systemd.services.fcgiwrap-cgit-code.serviceConfig.ReadOnlyPaths = root;
  systemd.services.fcgiwrap-cgit-private.serviceConfig.ReadOnlyPaths = root;

  age.secrets.code-basicAuth = {
    file = ../../secrets/code-basicAuth.age;
    owner = "nginx";
    group = "nginx";
    mode = "400";
  };

  # one shared password and bcrypt behind it: slow down guessing, per client address
  services.nginx.appendHttpConfig = ''
    limit_req_zone $binary_remote_addr zone=private-code:1m rate=2r/s;
  '';

  services.nginx.virtualHosts.${privateDomain} = {
    forceSSL = true;
    enableACME = true;
    basicAuthFile = config.age.secrets.code-basicAuth.path;
    # a page with its stylesheet and icon, or a clone, stays well inside the burst
    extraConfig = ''
      limit_req zone=private-code burst=20 nodelay;
      limit_req_status 429;
    '';
  };

  services.nginx.virtualHosts.code-upstream = {
    serverName = domain;
    listen = [ upstream ];
    extraConfig = ''
      # the client asked anubis on https, not this port
      absolute_redirect off;
      # before any location: the backend serves <name>, so git asking for gitea's
      # /<owner>/<name> or for <name>.git is pointed there
      rewrite ^/(?:kfm|fable|krebs)/([^/]+?)(?:\.git)?/(info/refs|git-upload-pack)$ /$1/$2 last;
      rewrite ^/([^/]+)\.git/(info/refs|git-upload-pack)$ /$1/$2 last;
    '';
    locations = {
      # gitea's web urls: browsers are sent to the matching cgit page
      "~ ^/(?:kfm|fable|krebs)(?:/|$)".extraConfig = ''
        rewrite ^/[^/]+/([^/]+)/src/branch/([^/]+)/(.*)$ /$1/tree/$3?h=$2 permanent;
        rewrite ^/[^/]+/([^/]+)/raw/branch/([^/]+)/(.*)$ /$1/plain/$3?h=$2 permanent;
        rewrite ^/[^/]+/([^/]+)/commit/([0-9a-f]+)$ /$1/commit/?id=$2 permanent;
        rewrite ^/[^/]+/([^/]+?)(?:\.git)?(?:/.*)?$ /$1/ permanent;
        rewrite ^ / permanent;
      '';
    };
  };

  # the page's texts are compiled in: the locales are embedded as the json files
  # they are, so they can be replaced in the binary, padded to their length
  services.anubis.package =
    pkgs.runCommand "anubis-${pkgs.anubis.version}"
      {
        inherit (pkgs.anubis) meta;
        nativeBuildInputs = [ pkgs.perl ];
      }
      ''
        cp ${pkgs.anubis}/bin/anubis anubis
        chmod u+w anubis
        # replace <count> <old> <new>: fails unless old is found count times
        replace() {
          N=$1 OLD=$2 NEW=$3 perl -0777 -i -pe '
            my ($n, $old, $new) = @ENV{qw(N OLD NEW)};
            die "$old: too short\n" if length $old < length $new;
            $new .= " " x (length($old) - length($new));
            my $found = s/\Q$old\E/$new/g;
            die "$old: found $found times, not $n\n" unless $found == $n;
          ' anubis
        }
        locales=${pkgs.anubis.src}/lib/localization/locales
        for locale in $locales/*.json; do
          old=$(grep -o '"making_sure_not_bot": *"[^"]*"' "$locale") || continue
          replace 1 "$old" '"making_sure_not_bot": "hello! robot?"'
        done
        replace 1 ' <a href="https://bsky.app/profile/celphase.bsky.social"' \
                  ' <a href="https://github.com/krebs"'
        grep -ho '"celphase": *"[^"]*"' $locales/*.json | sort | uniq -c |
        while read -r n old; do
          replace "$n" "$old" "''${old/CELPHASE/krebs}"
        done
        # a cached script ran before the elements it uses were there
        replace 1 'id="anubis-main" async' 'id="anubis-main" defer'
        install -D anubis $out/bin/anubis
      '';

  services.anubis.instances.code = {
    # no metrics server at all: anubis ignores an empty METRICS_BIND and falls back
    # to its built-in default, only the flag turns it off
    extraFlags = [ "-metrics-bind \"\"" ];
    settings = {
      BIND = "/run/anubis/anubis-code/anubis.sock";
      METRICS_BIND = "";
      TARGET = "http://${upstream.addr}:${toString upstream.port}";
      OG_PASSTHROUGH = true;
      SERVE_ROBOTS_TXT = true;
    };
  };

  users.users.nginx.extraGroups = [ config.services.anubis.instances.code.group ];

  services.nginx.virtualHosts.${domain} = {
    forceSSL = true;
    enableACME = true;
    locations = {
      "/".proxyPass = "http://unix:${config.services.anubis.instances.code.settings.BIND}";
      # anubis embeds its assets and only the paid build takes others, so nginx
      # answers for them
      "= /.within.website/x/xess/xess.min.css".alias = pkgs.writeText "anubis.css" ''
        html, body {
          background: #000;
          color: ${krebsRed};
          font-family: monospace;
          color-scheme: dark;
        }
        /* as wide as it gets, not as its text: the status changes every second */
        main {
          box-sizing: border-box;
          width: 100%;
          max-width: 50rem;
          padding: 0 1rem;
        }
        a {
          color: ${krebsRed};
          text-decoration: underline;
        }
        a:hover {
          color: #FF8C00;
        }
        /* room for what comes later, so nothing moves */
        html #status {
          min-height: 2lh;
        }
        html #image {
          aspect-ratio: 640 / 520;
        }
        html #progress:not([style]) {
          display: inline-block;
          visibility: hidden;
        }
        /* html: anubis sets the bar's colours in a style element after this sheet */
        html #progress {
          outline-color: ${krebsRed};
        }
        html .bar-inner {
          background-color: ${krebsRed};
        }
      '';
      # every mood of the mascot
      "~ ^/\\.within\\.website/x/cmd/anubis/static/img/".extraConfig = ''
        alias ${krebsMascot};
        types { }
        default_type image/svg+xml;
      '';
    };
  };
}
