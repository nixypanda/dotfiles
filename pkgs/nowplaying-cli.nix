{
  lib,
  stdenv,
  src,
}:
stdenv.mkDerivation {
  pname = "nowplaying-cli";
  version = "unstable-${builtins.substring 0 7 src.rev}";
  inherit src;

  postPatch = ''
    # Home Manager exposes the executable through profile symlinks.
    substituteInPlace src/nowplaying.mm \
      --replace-fail 'return [path stringByDeletingLastPathComponent];' \
      'return [[path stringByResolvingSymlinksInPath] stringByDeletingLastPathComponent];'
  '';

  makeFlags = [ "PREFIX=$(out)" ];

  meta = {
    description = "Control and inspect the active macOS media session";
    homepage = "https://github.com/kirtan-shah/nowplaying-cli";
    license = lib.licenses.gpl3Only;
    platforms = lib.platforms.darwin;
    mainProgram = "nowplaying-cli";
  };
}
