{
  lib,
  stdenv,
  fetchurl,
  makeBinaryWrapper,
  ripgrep,
  sysctl,
  unzip,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "opencode";
  version = "2.6.7";

  src = fetchurl {
    url = "https://github.com/anomalyco/opencode/releases/download/v${finalAttrs.version}/opencode-darwin-arm64.zip";
    hash = "sha256-2eM9yGEXhPmL/fKQpD+jzQjGw9qB4kG+pYP+CccozlE=";
  };

  sourceRoot = ".";

  nativeBuildInputs = [
    makeBinaryWrapper
    unzip
  ];

  dontBuild = true;
  # Stripping would invalidate the upstream code signature.
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 opencode $out/bin/opencode
    wrapProgram $out/bin/opencode \
      --set OPENCODE_DISABLE_AUTOUPDATE true \
      --prefix PATH : ${lib.makeBinPath [ sysctl ]} \
      --suffix PATH : ${lib.makeBinPath [ ripgrep ]}
    runHook postInstall
  '';

  meta = {
    description = "AI coding agent built for the terminal";
    homepage = "https://github.com/anomalyco/opencode";
    changelog = "https://github.com/anomalyco/opencode/releases/tag/v${finalAttrs.version}";
    license = lib.licenses.mit;
    mainProgram = "opencode";
    platforms = [ "aarch64-darwin" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
})
