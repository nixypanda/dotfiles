{
  # Do Not Track
  "privacy.donottrackheader.enabled" = true;
  "privacy.donottrackheader.value" = 1;

  # Tracking protection and isolation
  "privacy.resistFingerprinting" = false;
  "privacy.trackingprotection.pbmode.enabled" = true;
  "privacy.trackingprotection.enabled" = true;
  "privacy.trackingprotection.fingerprinting.enabled" = true;
  "privacy.trackingprotection.cryptomining.enabled" = true;
  "privacy.firstparty.isolate" = false;

  # Pings, beacons, and session identifiers
  # Disabling this breaks the Google Meet camera.
  "browser.send_pings" = true;
  "security.ssl.disable_session_identifiers" = true;
  "beacon.enabled" = false;

  # Fingerprinting and link tracking
  "dom.battery.enabled" = false;
  "media.navigator.enabled" = false;
  "signon.autofillForms" = false;
  # Breaks web apps that rely on the API, such as Discord.
  "dom.webaudio.enabled" = false;
  "media.video_stats.enabled" = false;
  "privacy.query_stripping" = true;

}
