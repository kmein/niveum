{
  config,
  lib,
  pkgs,
  ...
}:
{
  users.users.applicative = {
    name = "asg";
    description = "Applicative Systems";
    hashedPasswordFile = config.age.secrets.kfm-password.path;
    home = "/home/applicative";
    uid = 1001;
    isNormalUser = true;
    extraGroups = [
      "pipewire"
      "audio"
    ];
  };

  services.tailscale.enable = true;
  # nixpkgs orders it after network-online, which holds up multi-user.target for as long as
  # NetworkManager takes to connect; tailscaled follows network changes on its own anyway
  systemd.services.tailscaled = {
    after = lib.mkForce [ ];
    wants = lib.mkForce [ ];
  };

  environment.systemPackages = [
    pkgs.ghostty
    pkgs.gpu-screen-recorder-gtk
    pkgs.shotcut
  ];

  programs.gpu-screen-recorder.enable = true;

  # only in this user's session; `me` keeps the stylix-generated niveum wallpaper
  niphas.wallpaper.perUser.${config.users.users.applicative.name} =
    pkgs.callPackage ../packages/applicative-wallpaper.nix
      {
        inherit (config.lib.stylix) colors;
      };

  # to run nspawn in nix sandbox
  nix.settings = {
    auto-allocate-uids = true;
    system-features = [ "uid-range" ];
    experimental-features = [
      "auto-allocate-uids"
      "cgroups"
    ];
    use-cgroups = true;
  };

  services.restic.backups.niveum = {
    extraBackupArgs = [
      "--exclude=${config.users.users.applicative.home}/src/nixpkgs/.git"
    ];
    paths = [
      config.users.users.applicative.home
    ];
  };

  # systemd-nspawn needs root; asg is not an admin, so run0 would ask for kfm's password
  security.polkit.extraConfig = ''
    polkit.addRule(function(action, subject) {
      if (action.id == "org.freedesktop.systemd1.manage-units" &&
          subject.user == "${config.users.users.applicative.name}")
        return polkit.Result.AUTH_SELF_KEEP;
    });
  '';
}
