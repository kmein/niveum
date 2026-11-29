{
  config,
  pkgs,
  ...
}:
let
  staggeredVersioning = {
    type = "staggered";
    # seconds, unlike the gui's days
    params.maxAge = toString (30 * 24 * 60 * 60);
  };
in
{
  systemd.user.services.systemd-tmpfiles-clean = {
    enable = true;
    wantedBy = [ "default.target" ];
    startAt = "daily";
    script = "systemd-tmpfiles --user --clean";
    serviceConfig = {
      Type = "oneshot";
    };
  };

  systemd.user.tmpfiles.users.me.rules =
    map pkgs.lib.niveum.tmpfilesConfig [
      {
        type = "d";
        mode = "0755";
        age = "7d";
        path = "${config.users.users.me.home}/sync/Downloads";
      }
      {
        type = "e";
        age = "30d";
        path = "${config.users.users.me.home}/.cache";
      }
    ]
    # aging out single files would corrupt these rather than shrink them: nix's
    # caches are git object stores, rclone's vfs cache may hold unuploaded
    # writes, iamb keeps its matrix session and e2ee keys in sqlite there
    ++
      map
        (
          path:
          pkgs.lib.niveum.tmpfilesConfig {
            type = "x";
            path = "${config.users.users.me.home}/.cache/${path}";
          }
        )
        [
          "nix"
          "rclone"
          "iamb/profiles"
        ]
    ++
      map
        (
          path:
          pkgs.lib.niveum.tmpfilesConfig {
            type = "L+";
            user = config.users.users.me.name;
            group = config.users.users.me.group;
            mode = "0755";
            argument = "${config.users.users.me.home}/sync/${path}";
            path = "${config.users.users.me.home}/${path}";
          }
        )
        [
          ".ssh"
          ".gnupg"
          ".passage"
          ".pki"
          ".local/share/aerc"
        ];

  services.gnome.gnome-keyring.enable = true;
  security.pam.services.lightdm.enableGnomeKeyring = true;

  environment.systemPackages = [
    (pkgs.writers.writeDashBin "book" ''
      set -efu
      book="$(${pkgs.findutils}/bin/find ${config.users.users.me.home}/sync/Books -type f | ${pkgs.fzf}/bin/fzf)"
      exec ${pkgs.zathura}/bin/zathura "$book"
    '')
  ];

  services.syncthing = {
    enable = true;
    user = "kfm";
    openDefaultPorts = true;
    configDir = "/home/kfm/.config/syncthing";
    dataDir = "/home/kfm/.config/syncthing";
    cert = config.age.secrets.syncthing-cert.path;
    key = config.age.secrets.syncthing-key.path;
    settings = {
      devices = pkgs.lib.niveum.syncthingIds;
      folders = {
        "${config.users.users.me.home}/sync" = {
          devices = [
            "manakish"
            "fatteh"
          ];
          label = "sync";
          versioning = staggeredVersioning;
        };
        "${config.users.users.me.home}/mobile" = {
          devices = [
            "manakish"
            "fatteh"
          ];
          id = "mobile";
          label = "mobile";
          versioning = staggeredVersioning;
        };
      };
    };
  };

  home-manager.users.me.services.syncthing.tray.enable = true;
}
