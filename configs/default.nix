{
  config,
  ...
}:
{
  imports = [
    ./desktop-core.nix
    {
      users.users.me.hashedPasswordFile = config.age.secrets.kfm-password.path;
      age.secrets.kfm-password.file = ../secrets/kfm-password.age;
    }
    {
      age.secrets = {
        di-fm-key = {
          file = ../secrets/di-fm-key.age;
          owner = config.users.users.me.name;
          group = config.users.users.me.group;
          mode = "440";
        };
      };
    }
    ./backup.nix
    ./mail.nix
    ./sneakernet.nix
    ./irc.nix
    ./dav.nix
    ./focus.nix
    ./lid.nix
    ./syncthing.nix
    ./hledger.nix
    ./agents
    ./kiwix
    ./haskell.nix
    ./uni.nix
    ./editor.nix
    ./packages.nix
    ./printing.nix
    ./podman.nix
    ./tts
    {
      programs.zsh.interactiveShellInit = ''
        hash -d nixos=/etc/nixos niveum=${config.users.users.me.home}/state/src/niveum
      '';

      home-manager.users.me = {
        xdg.userDirs =
          let
            pictures = "${config.users.users.me.home}/sync/Bilder";
          in
          {
            setSessionVariables = true;
            enable = true;
            documents = "${config.users.users.me.home}/sync/Documents";
            desktop = "/tmp";
            download = "${config.users.users.me.home}/sync/Downloads";
            music = "${config.users.users.me.home}/mobile/audio";
            videos = pictures;
            pictures = pictures;
          };
      };
    }
  ];
}
