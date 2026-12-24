{
  # Cookies, referrer, and site storage
  "network.cookie.cookieBehavior" = 1;
  # Spoofing breaks Google Sheets and other sites.
  "network.http.referer.spoofSource" = false;
  "dom.storage.enabled" = true;
  "dom.indexedDB.enabled" = true;
  "browser.cache.offline.enable" = false;
  "browser.sessionstore.privacy_level" = 2;

  # Prefetching and speculative connections
  "network.prefetch-next" = false;
  "network.dns.disablePrefetch" = true;
  "network.dns.disablePrefetchFromHTTPS" = true;
  "network.predictor.enabled" = false;
  "network.predictor.enable-prefetch" = false;
  "network.http.speculative-parallel-limit" = 0;
  "browser.urlbar.speculativeConnect.enabled" = false;

  # New tab thumbnails
  "privacy.usercontext.about_newtab_segregation.enabled" = true;

  # WebGL, WebRTC, and clipboard
  # Figma needs WebGL.
  "webgl.disabled" = false;
  "webgl.renderer-string-override" = " ";
  "webgl.vendor-string-override" = " ";
  # Google Meet needs WebRTC.
  "media.peerconnection.enabled" = true;
  # Lets sites such as Slack handle multiline paste.
  "dom.event.clipboardevents.enabled" = true;

  # Address bar and search
  "browser.search.suggest.enabled" = true;
  "keyword.enabled" = true;
  "browser.fixup.alternate.enabled" = true;
}
