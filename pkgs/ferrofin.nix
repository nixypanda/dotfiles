{
  lib,
  stdenv,
  fetchurl,
  autoPatchelfHook,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "ferrofin";
  version = "1.5.3";

  src = fetchurl {
    url = "https://github.com/mangoleaf/ferrofin/releases/download/v${finalAttrs.version}/ferrofin-v${finalAttrs.version}-x86_64-unknown-linux-gnu.tar.gz";
    hash = "sha256-Y6S9lUCA3pXeuMBW3D9N51FFPUMmHFRZALS11Eg6nCg=";
  };

  sourceRoot = "ferrofin-v${finalAttrs.version}-x86_64-unknown-linux-gnu";

  nativeBuildInputs = [ autoPatchelfHook ];

  dontBuild = true;
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 ferrofin-server $out/bin/ferrofin-server
    install -Dm644 LICENSE $out/share/ferrofin/LICENSE
    install -Dm644 README.md $out/share/ferrofin/README.md
    runHook postInstall
  '';

  meta = {
    description = "Drop-in Rust implementation of the Jellyfin media server";
    homepage = "https://github.com/mangoleaf/ferrofin";
    license = lib.licenses.gpl3Only;
    mainProgram = "ferrofin-server";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
})
