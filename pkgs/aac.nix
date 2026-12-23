{
  lib,
  stdenv,
  fetchurl,
}:

stdenv.mkDerivation (finalAttrs: {
  pname = "aac";
  version = "0.11.0";

  src = fetchurl {
    url = "https://github.com/bitwarden/agent-access/releases/download/v${finalAttrs.version}/aac-macos-aarch64.tar.gz";
    hash = "sha256-XSCSPku5ZJ713yeY2aoOlbShhAzmY9MJFTQXehGCMcE=";
  };

  sourceRoot = ".";

  dontBuild = true;
  # Stripping would invalidate the upstream code signature.
  dontStrip = true;

  installPhase = ''
    runHook preInstall
    install -Dm755 aac $out/bin/aac
    runHook postInstall
  '';

  meta = {
    description = "Share individual password manager credentials with agents, with approval";
    homepage = "https://github.com/bitwarden/agent-access";
    changelog = "https://github.com/bitwarden/agent-access/releases/tag/v${finalAttrs.version}";
    license = lib.licenses.asl20;
    mainProgram = "aac";
    platforms = [ "aarch64-darwin" ];
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
})
