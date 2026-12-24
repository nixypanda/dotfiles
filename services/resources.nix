# Shared resource policy; each service sets its own memory limits. CPU weights
# only matter when cores are contended, so idle cores stay usable. nix-daemon
# is left out on purpose, so that builds can use whatever is free.
let
  core = {
    CPUWeight = 500;
    OOMScoreAdjust = -500;
  };
in
{
  systemd = {
    slices.background = {
      description = "Downloaders, indexers, and library managers";
      sliceConfig = {
        CPUWeight = 30;
        MemoryHigh = "6G";
        # oomd kills one service in the slice, not all of them. The high limit
        # avoids kills for ordinary slowdowns at MemoryHigh.
        ManagedOOMMemoryPressure = "kill";
        ManagedOOMMemoryPressureLimit = "80%";
      };
    };

    services = {
      caddy.serviceConfig = core;
      pihole-ftl.serviceConfig = core;
      tailscaled.serviceConfig = core;
      # No OOMScoreAdjust: login sessions would inherit it, and sshd already
      # protects its own listener.
      sshd.serviceConfig.CPUWeight = core.CPUWeight;
    };
  };
}
