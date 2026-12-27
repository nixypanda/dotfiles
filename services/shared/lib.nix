{ lib }:
{
  mkHardening =
    {
      addressFamilies,
      privateDevices ? false,
      removeIPC ? false,
      restrictSUIDSGID ? false,
      localhostOnly ? false,
    }:
    {
      CapabilityBoundingSet = "";
      LockPersonality = true;
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectClock = true;
      ProtectControlGroups = true;
      ProtectHome = true;
      ProtectHostname = true;
      ProtectKernelLogs = true;
      ProtectKernelModules = true;
      ProtectKernelTunables = true;
      ProtectSystem = "strict";
      RestrictAddressFamilies = addressFamilies;
      RestrictNamespaces = true;
      RestrictRealtime = true;
      SystemCallArchitectures = "native";
    }
    // lib.optionalAttrs privateDevices { PrivateDevices = true; }
    // lib.optionalAttrs removeIPC { RemoveIPC = true; }
    // lib.optionalAttrs restrictSUIDSGID { RestrictSUIDSGID = true; }
    // lib.optionalAttrs localhostOnly {
      IPAddressDeny = "any";
      IPAddressAllow = [
        "127.0.0.0/8"
        "::1"
      ];
    };

  mkBackgroundLimits =
    {
      memoryHigh ? null,
      memoryMax,
      slice ? null,
    }:
    {
      MemoryMax = memoryMax;
    }
    // lib.optionalAttrs (memoryHigh != null) { MemoryHigh = memoryHigh; }
    // lib.optionalAttrs (slice != null) { Slice = slice; };
}
