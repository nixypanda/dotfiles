{
  lib,
  rustPlatform,
  fetchFromGitHub,
  pkg-config,
  ffmpeg_7,
  octo,
}:

rustPlatform.buildRustPackage (finalAttrs: {
  pname = "octo-sonic";
  inherit (octo) version;

  src = fetchFromGitHub {
    owner = "winters27";
    repo = "octo";
    tag = finalAttrs.version;
    hash = "sha256-r/xTrcGMU4+nlgmbzDD/H6enjjdNCc14DC3ekTWXys8=";
  };

  sourceRoot = "${finalAttrs.src.name}/sonic";

  cargoHash = "sha256-ZTqelTF3Od6f40H3q21UO5Y+RgSDzJtNwoQKTXvPpMg=";

  # Upstream only runs this in a container, on a fixed port and every interface.
  postPatch = ''
    substituteInPlace src/main.rs \
      --replace-fail 'bind("0.0.0.0:8080").await.expect("port 8080")' \
        'bind(std::env::var("LISTEN_ADDRESS").expect("LISTEN_ADDRESS")).await.expect("listen address")'
  '';

  nativeBuildInputs = [
    pkg-config
    rustPlatform.bindgenHook
  ];

  # The FFmpeg major version upstream's image links.
  buildInputs = [ ffmpeg_7 ];

  meta = {
    description = "Song analysis service for Octo's transitions and Sounds alike radio";
    homepage = "https://github.com/winters27/octo";
    license = lib.licenses.gpl3Only;
    mainProgram = "octo-sonic";
    platforms = lib.platforms.linux;
  };
})
