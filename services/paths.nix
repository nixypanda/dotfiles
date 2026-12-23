let
  mediaRoot = "/srv/media";
  stateRoot = "/srv/.state";
in
{
  inherit mediaRoot stateRoot;

  library = {
    movies = "${mediaRoot}/library/movies";
    shows = "${mediaRoot}/library/shows";
    music = "${mediaRoot}/library/music";
    musicBeets = "${mediaRoot}/library/music-beets";
    books = "${mediaRoot}/library/books";
    manga = "${mediaRoot}/library/manga";
    audiobooks = "${mediaRoot}/library/audiobooks";
    photos = "${mediaRoot}/library/photos";
  };

  downloads = {
    torrents = "${mediaRoot}/downloads/torrents";
    audiobooks = "${mediaRoot}/downloads/audiobooks";
    soulbeet = "${mediaRoot}/downloads/soulbeet";
  };

  cache = {
    stremioDebrief = "${mediaRoot}/cache/stremio-debrief";
  };

  state = {
    nixarr = "${stateRoot}/nixarr";
    ferrofin = "${stateRoot}/ferrofin";
    scryer = "${stateRoot}/scryer";
    navidrome = "${stateRoot}/navidrome";
    soulbeet = "${stateRoot}/soulbeet";
    homeAssistant = "${stateRoot}/home-assistant";
    bookorbit = "${stateRoot}/bookorbit";
  };

  backupStatus = "/var/lib/homelab-backup-status/latest.json";
}
