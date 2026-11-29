{
  # collect when the store runs short instead of on a timer, so a laptop offline
  # still finds the build inputs a nightly gc would have deleted
  nix.settings = {
    min-free = 1024 * 1024 * 1024;
    max-free = 3 * 1024 * 1024 * 1024;
  };
}
