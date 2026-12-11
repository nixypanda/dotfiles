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
    musicSoulSync = "${mediaRoot}/library/music-soulsync";
    books = "${mediaRoot}/library/books";
    manga = "${mediaRoot}/library/manga";
    audiobooks = "${mediaRoot}/library/audiobooks";
  };

  downloads = {
    torrents = "${mediaRoot}/downloads/torrents";
    audiobooks = "${mediaRoot}/downloads/audiobooks";
    soulsync = "${mediaRoot}/downloads/soulsync";
  };

  cache = {
    stremioDebrief = "${mediaRoot}/cache/stremio-debrief";
  };

  state = {
    nixarr = "${stateRoot}/nixarr";
    ferrofin = "${stateRoot}/ferrofin";
    scryer = "${stateRoot}/scryer";
    soulsync = "${stateRoot}/soulsync";
    homeAssistant = "${stateRoot}/home-assistant";
    bookorbit = "${stateRoot}/bookorbit";
  };
}
