{
  lib,
  stdenv,
  fetchurl,
  makeWrapper,
  deno,
  ffmpeg,
  python3,
  octo,
}:

let
  # The shim updates yt-dlp in place with `yt-dlp -U`, which only upstream's
  # zipapp supports, so nixpkgs' yt-dlp cannot be used here.
  ytDlp = fetchurl {
    url = "https://github.com/yt-dlp/yt-dlp/releases/download/2026.12.12/yt-dlp";
    hash = "sha256-ZNwj/NGDixwIXSC05gxjrdfYhH+TNI9Y8o3JHd+aB88=";
    executable = false;
  };

  python = python3.withPackages (ps: [
    ps.flask
    ps.gunicorn
    ps.requests
    ps.ytmusicapi
  ]);
in
stdenv.mkDerivation (finalAttrs: {
  pname = "octo-yt-dlp-shim";
  inherit (octo) version;

  src = fetchurl {
    url = "https://github.com/winters27/octo/releases/download/${finalAttrs.version}/octo-yt-dlp-shim-${finalAttrs.version}.tar.gz";
    hash = "sha256-rgJEbVQKJRDM0oa4Q9CZ/By3vEfW5wdmsYLa2Q9hrkE=";
  };

  nativeBuildInputs = [ makeWrapper ];

  dontBuild = true;

  # One worker: the loudness queue lives in that worker's memory.
  installPhase = ''
    runHook preInstall
    mkdir -p $out/share/octo-yt-dlp-shim
    cp *.py LICENSE $out/share/octo-yt-dlp-shim/
    install -m755 ${ytDlp} $out/share/octo-yt-dlp-shim/yt-dlp
    makeWrapper ${python}/bin/gunicorn $out/bin/octo-yt-dlp-shim \
      --prefix PATH : ${
        lib.makeBinPath [
          deno
          ffmpeg
          python
        ]
      } \
      --set YTDLP_DIST_PATH $out/share/octo-yt-dlp-shim/yt-dlp \
      --add-flags "--chdir $out/share/octo-yt-dlp-shim -w 1 --threads 128 --timeout 120 app:app"
    runHook postInstall
  '';

  # The zipapp's `#!/usr/bin/env python3` must survive a self-update, which
  # downloads it again, so patching it here would only hide a missing python3.
  dontPatchShebangs = true;

  meta = {
    description = "yt-dlp HTTP service that Octo streams outside songs through";
    homepage = "https://github.com/winters27/octo";
    license = lib.licenses.gpl3Only;
    mainProgram = "octo-yt-dlp-shim";
    platforms = lib.platforms.linux;
  };
})
