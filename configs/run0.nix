{
  # polkit's admin identity, which run0 authenticates against
  users.users.me.extraGroups = [ "wheel" ];
  security.run0.enable = true;
}
