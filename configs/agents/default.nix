# instructions for claude code, skills from niphas; omp reads them from ~/.claude too.
# proprietary skills stay unmanaged in ~/.claude/skills, out of this public repo.
#
# the agents run in sbox (bubblewrap + pasta): they see the git checkout they
# were started in (with --here: the directory itself), their own state dirs
# and /nix, but not ~/.ssh, the ssh and gpg agents, gh, passage, /run/agenix,
# the session bus or the compositor. they still share our uid, so
# nix.settings.trusted-users must not contain us: a trusted nix user is root.
{
  pkgs,
  lib,
  self,
  ...
}:
let
  llm = {
    host = "ai.r";
    port = 4000;
  };

  # the signing key stays outside; re-sign with `git rebase -S` before pushing
  sbox = pkgs.sbox.override {
    env = {
      GIT_CONFIG_COUNT = "1";
      GIT_CONFIG_KEY_0 = "commit.gpgsign";
      GIT_CONFIG_VALUE_0 = "false";
    };
  };

  # the overlays and the LAN reach services that trust our own addresses
  # (alertmanager, prometheus). rules rather than routes:
  # pasta copies the host's on-link routes, which would be more specific than
  # any unreachable route. set up outside the sandbox's user namespace, so the
  # agent cannot remove them.
  blockPrivateNetworks = pkgs.writeShellScript "block-private-networks" ''
    set -euo pipefail
    PATH=${
      lib.makeBinPath [
        pkgs.iproute2
        pkgs.coreutils
        pkgs.gnugrep
        pkgs.getent
      ]
    }
    # private ranges (42::/16 is retiolum, fc00::/7 hyprspace), plus whatever
    # is on-link or routed by the LAN, e.g. its global ipv6 prefix
    block() {
      family=$1
      shift
      { printf '%s\n' "$@"; ip "$family" route show table main | cut -d' ' -f1; } |
        grep -v -e '^default$' -e '^fe80:' | sort -u |
        while read -r net; do ip "$family" rule add prio 100 to "$net" prohibit; done
    }
    block -4 10.0.0.0/8 100.64.0.0/10 172.16.0.0/12 192.168.0.0/16
    block -6 42::/16 fc00::/7
    # the one way through: omp's models. a host gone from /etc/hosts must not
    # keep the sandbox from starting
    { getent hosts ${llm.host} || true; } | cut -d' ' -f1 | { grep : || true; } |
      while read -r addr; do
        ip -6 rule add prio 99 to "$addr" ipproto tcp dport ${toString llm.port} lookup main
      done
  '';

  sandboxed =
    {
      name,
      exe,
      state,
    }:
    pkgs.writeShellScriptBin name ''
      # --yolo runs the agent directly, without the sbox wrapper
      if [ "''${1-}" = --yolo ]; then
        shift
        exec ${exe} "$@"
      fi

      # sbox mounts the project read-write, so never start it above a checkout,
      # unless --here asks for this very directory
      if [ "''${1-}" = --here ]; then
        shift
        top=$PWD
      else
        top=$(${lib.getExe pkgs.git} rev-parse --show-toplevel 2>/dev/null) || {
          echo "${name}: not in a git checkout; refusing to sandbox $PWD (--here to insist)" >&2
          exit 1
        }
      fi
      top=$(realpath "$top")
      case "$(realpath "$HOME")/" in
      "''${top%/}/"*)
        echo "${name}: refusing to sandbox $top, it contains $HOME" >&2
        exit 1
        ;;
      esac
      unset SSH_AUTH_SOCK WAYLAND_DISPLAY DISPLAY
      exec ${lib.getExe sbox} --ephemeral --no-share --history off \
        --chdir "$top" \
        --net-setup ${lib.escapeShellArg blockPrivateNetworks} \
        --persist "$HOME/.cache" \
        ${lib.concatMapStringsSep " " (path: ''--bind-try "$HOME/${path}" "$HOME/${path}"'') state} \
        -- ${lib.getExe pkgs.bash} -c 'cd "$0" && exec "$@"' "$PWD" ${exe} "$@"
    '';

  # llm-agents' omp launcher prepends libraries from its own nixpkgs to
  # LD_LIBRARY_PATH, and every child inherits them; chromium from ours then
  # loads a libstdc++ built for a newer glibc and dies
  chromium = pkgs.writeShellScriptBin "chromium" ''
    unset LD_LIBRARY_PATH
    exec ${lib.getExe pkgs.chromium} "$@"
  '';

  omp =
    (self.wrapperModules.omp.apply {
      inherit pkgs;
      settings.enabledProviders = [ "claude" ];
      # for the browser tool, and for agents calling chromium themselves
      env.PUPPETEER_EXECUTABLE_PATH = lib.getExe chromium;
      extraPackages = [ chromium ];
    }).wrapper;

  # ponytail's hooks run node, and skip silently without it
  claude = pkgs.writeShellScript "claude" ''
    PATH=${lib.makeBinPath [ pkgs.nodejs ]}''${PATH:+:$PATH}
    exec ${lib.getExe pkgs.claude-code} "$@"
  '';
in
{
  # omp reads custom providers from here only, not from the settings overlay;
  # discovery asks the server what it serves, so no model is named here
  home-manager.users.me.home.file.".omp/agent/models.yml".source =
    (pkgs.formats.yaml { }).generate "models.yml"
      {
        providers.ai = {
          baseUrl = "http://${llm.host}:${toString llm.port}/v1";
          api = "openai-completions";
          auth = "none";
          discovery.type = "openai-models-list";
        };
      };

  home-manager.users.me.programs.claude-code = {
    enable = true;
    # the binary is the sandboxed one below; settings.json stays writable
    # for /model and /effort, the settings below are merged into it
    package = null;
    mutableSettings = true;
    context = ./instructions.md;
    inherit (self.inputs.niphas) skills;
  };

  home-manager.users.me.home.file.".claude/output-styles/verdeutscht.md".source =
    self.inputs.niphas.outputStyles.verdeutscht;

  home-manager.users.me.programs.claude-code = {
    settings = {
      theme = "dark";
      switchModelsOnFlag = false;
      skipWorkflowUsageWarning = true;
      # marketplace installs of what is declared here; removing a key from
      # settings would not remove it from the merged file
      enabledPlugins = lib.genAttrs [
        "clangd-lsp@claude-plugins-official"
        "frontend-design@claude-plugins-official"
        "lua-lsp@claude-plugins-official"
        "pyright-lsp@claude-plugins-official"
        "rust-analyzer-lsp@claude-plugins-official"
        "typescript-lsp@claude-plugins-official"
        "ponytail@ponytail"
      ] (_: false);
    };
    plugins = {
      ponytail = self.inputs.claude-ponytail;
      frontend-design = "${self.inputs.claude-plugins-official}/plugins/frontend-design";
    };
    # as in the official *-lsp plugins, with the servers from the store
    lspServers = {
      clangd = {
        command = lib.getExe' pkgs.clang-tools "clangd";
        args = [ "--background-index" ];
        extensionToLanguage = {
          ".c" = "c";
          ".h" = "c";
          ".cpp" = "cpp";
          ".cc" = "cpp";
          ".cxx" = "cpp";
          ".hpp" = "cpp";
          ".hxx" = "cpp";
          ".C" = "cpp";
          ".H" = "cpp";
        };
      };
      lua = {
        command = lib.getExe pkgs.lua-language-server;
        extensionToLanguage.".lua" = "lua";
      };
      pyright = {
        command = lib.getExe' pkgs.pyright "pyright-langserver";
        args = [ "--stdio" ];
        extensionToLanguage = {
          ".py" = "python";
          ".pyi" = "python";
        };
      };
      rust-analyzer = {
        command = lib.getExe pkgs.rust-analyzer;
        extensionToLanguage.".rs" = "rust";
      };
      typescript = {
        command = lib.getExe pkgs.typescript-language-server;
        args = [ "--stdio" ];
        extensionToLanguage = {
          ".ts" = "typescript";
          ".tsx" = "typescriptreact";
          ".js" = "javascript";
          ".jsx" = "javascriptreact";
          ".mts" = "typescript";
          ".cts" = "typescript";
          ".mjs" = "javascript";
          ".cjs" = "javascript";
        };
      };
    };
  };

  environment.systemPackages = [
    (sandboxed {
      name = "omp";
      exe = lib.getExe omp;
      state = [
        ".omp"
        ".claude"
        ".claude.json"
      ];
    })
    (sandboxed {
      name = "claude";
      exe = claude;
      state = [
        ".claude"
        ".claude.json"
      ];
    })
  ];
}
