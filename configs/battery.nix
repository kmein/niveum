{ pkgs, ... }:
{
  environment.systemPackages = [ pkgs.powertop ];

  powerManagement.powertop.enable = true;

  # thinkpad_acpi exposes them; staying between 80 and 95 % spares the battery on mains
  systemd.services.charge-thresholds = {
    description = "battery charge thresholds";
    wantedBy = [ "multi-user.target" ];
    serviceConfig.Type = "oneshot";
    # end first, since start must stay below it
    script = ''
      echo 95 > /sys/class/power_supply/BAT0/charge_control_end_threshold
      echo 80 > /sys/class/power_supply/BAT0/charge_control_start_threshold
    '';
  };
}
