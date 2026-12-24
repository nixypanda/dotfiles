{
  lib,
  stdenv,
  fetchurl,
  autoPatchelfHook,
  makeWrapper,
  chromaprint,
  ffmpeg,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "octo";
  version = "2026.12.18";

  src = fetchurl {
    url = "https://github.com/winters27/octo/releases/download/${finalAttrs.version}/octo-${finalAttrs.version}-linux-amd64.tar.gz";
    hash = "sha256-kHpITYtrfIWW6Merk4B8NZSWwD1Gf5JJtZJTLGON5Lk=";
  };

  nativeBuildInputs = [
    autoPatchelfHook
    makeWrapper
  ];

  buildInputs = [ stdenv.cc.cc.lib ];

  dontBuild = true;
  dontStrip = true;

  # Octo finds wwwroot, Assets, data and native-install.txt beside its binary.
  installPhase = ''
    runHook preInstall
    mkdir -p $out/share/octo
    cp -r octo wwwroot Assets data licenses LICENSE native-install.txt $out/share/octo/
    makeWrapper $out/share/octo/octo $out/bin/octo \
      --prefix PATH : ${
        lib.makeBinPath [
          chromaprint
          ffmpeg
        ]
      }
    runHook postInstall
  '';

  meta = {
    description = "Self-hosted music server with outside search, streaming and downloads";
    homepage = "https://github.com/winters27/octo";
    license = lib.licenses.gpl3Only;
    mainProgram = "octo";
    platforms = [ "x86_64-linux" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
})
