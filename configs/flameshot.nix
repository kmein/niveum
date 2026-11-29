{
  lib,
  pkgs,
  ...
}:
{
  home-manager.users.me = {
    services.flameshot = {
      enable = true;
      settings.General = {
        autoCloseIdleDaemon = true;
        drawColor = "#ff0000";
        drawThickness = 2;
        showDesktopNotification = true;
        disabledTrayIcon = true;
        showHelp = false;
        squareMagnifier = true;
        uploadWithoutConfirmation = true;
      };
    };
  };
}
