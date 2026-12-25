{
  lib,
  stdenv,
  fetchurl,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "scryer";
  version = "0.24.0";

  src = fetchurl {
    url = "https://github.com/scryer-media/scryer/releases/download/scryer-v${finalAttrs.version}/scryer-linux-x86_64-portable.tar.gz";
    hash = "sha256-mLbFNHEgjBcX+g5lzLhuQW89/7LHJCHtN/HEyPCVNts=";
  };

  sourceRoot = ".";

  dontBuild = true;
  dontPatchELF = true;
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 scryer $out/bin/scryer
    runHook postInstall
  '';

  meta = {
    description = "Self-hosted media manager for movies, series, and anime";
    homepage = "https://github.com/scryer-media/scryer";
    license = lib.licenses.gpl3Only;
    mainProgram = "scryer";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
})
