{
  lib,
  stdenv,
  fetchFromGitHub,
  buildNpmPackage,
  rustPlatform,
  cargo,
  rustc,
  dioxus-cli,
  wasm-bindgen-cli_0_2_114,
  pkg-config,
  lld,
  binaryen,
  openssl,
  sqlite,
  makeWrapper,
  nodejs_22,
  python313,
  ffmpeg,
  flac,
}:

let
  # Pinned to master at build time; upstream's newest stable tag (v0.10.0)
  # predates the 1.0.0-alpha-12 crate versions this rev ships.
  rev = "6bdf588cb8023956f90c366d6a2571ab5f593f04";

  version = "unstable-2026-12-11";

  src = fetchFromGitHub {
    owner = "terry90";
    repo = "soulbeet";
    inherit rev;
    hash = "sha256-iCU+pGs0UtTvWFjW7//iHpa6SKuR4paf0z9+hrpkkWc=";
  };

  # Tailwind CSS, built the way upstream's Dockerfile builds it
  # (node22 + `npx @tailwindcss/cli`). The generated CSS must be in place
  # before `dx bundle` collects web/assets.
  tailwind = buildNpmPackage {
    pname = "soulbeet-tailwind";
    inherit version src;
    sourceRoot = "${src.name}";
    nodejs = nodejs_22;
    npmDepsHash = "sha256-bhREamk+PSGQypqFY8UGdS9LB/Cj+TAIM7S6Se0ePk8=";
    buildPhase = ''
      runHook preBuild
      npx @tailwindcss/cli -i ./web/assets/input.css -o ./web/assets/tailwind.css
      runHook postBuild
    '';
    installPhase = ''
      runHook preInstall
      mkdir -p $out
      cp web/assets/tailwind.css $out/tailwind.css
      runHook postInstall
    '';
  };

  # Python/beets env. Upstream pins beets 2.11.0 in a CPython 3.11 venv
  # (Dockerfile beets-builder, build/requirements-beets.txt). Two locked-
  # nixpkgs facts force deviations from that pin, both verified by build:
  #   - python313Packages.beets is 2.14.1, which removed
  #     `beets.ui._configure` that upstream's embedded probe.py calls, so
  #     the server's beets health probe fails ("beets cannot start") and
  #     imports cannot work. Override beets to upstream's exact 2.11.0 pin
  #     instead: same nixpkgs deps (mediafile 0.17.0 matches upstream's
  #     pin), poetry-core backend (2.11 predates nixpkgs' hatchling switch).
  #   - The python3.11 set cannot evaluate a beets env at all in this
  #     nixpkgs (sphinx 9.1 dropped 3.11; pulled into requiredPythonModules
  #     via beets/mediafile). beets 2.11.0 declares >=3.10,<3.15 and its
  #     probe passes on 3.13 (import_hook=true), so run it on python313.
  beets211 =
    ps:
    (ps.beets.override { doCheck = false; }).overrideAttrs (old: {
      version = "2.11.0";
      src = fetchFromGitHub {
        owner = "beetbox";
        repo = "beets";
        tag = "v2.11.0";
        hash = "sha256-fi6D0P2GtEO41VL6UKAArRedZVxw97yqDUAoilktUho=";
      };
      nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ ps.poetry-core ];
    });

  python = python313.withPackages (ps: [
    (beets211 ps)
    ps.requests
    ps.musicbrainzngs
  ]);
in
stdenv.mkDerivation (finalAttrs: {
  pname = "soulbeet";
  inherit version src;

  __structuredAttrs = true;

  cargoDeps = rustPlatform.fetchCargoVendor {
    inherit (finalAttrs) pname src version;
    hash = "sha256-Mly41su3HdnYtongYd+524jDpaWtH6mO7EAb82kYIgs=";
  };

  nativeBuildInputs = [
    rustPlatform.cargoSetupHook
    cargo
    rustc
    dioxus-cli
    # Cargo.lock pins wasm-bindgen 0.2.114; nixpkgs' dioxus-cli wrapper
    # puts wasm-bindgen-cli 0.2.127 on the suffix of PATH, so provide the
    # matching CLI explicitly (nativeBuildInputs come first on PATH).
    wasm-bindgen-cli_0_2_114
    # nixpkgs rustc is built --disable-lld, but the wasm32 target's
    # default linker is lld (wasm-ld); dx bundle fails without it.
    lld
    # dx bundle runs wasm-opt (binaryen) when writing the wasm executable.
    binaryen
    pkg-config
    makeWrapper
  ];

  # sqlx-macros links the system sqlite3 (libsqlite3-sys unbundled path).
  buildInputs = [
    openssl
    sqlite
  ];

  # Let nix-update refresh the Tailwind build's separate npm dependency hash.
  passthru = { inherit tailwind; };

  env.BUILD_ID = lib.substring 0 7 rev;

  buildPhase = ''
    runHook preBuild

    cp ${tailwind}/tailwind.css web/assets/tailwind.css

    # dx wants a writable HOME for its caches; the sandbox HOME is not one.
    export HOME="$(mktemp -d)"

    dx bundle --package web --release

    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    mkdir -p $out/share/soulbeet/server $out/share/soulbeet/beets_plugins

    # The dx bundle: the server binary plus its public/ web assets.
    cp -a target/dx/web/release/web/. $out/share/soulbeet/server/

    # Bundled beets plugins (mbtwopass for the light tier), as the image
    # ships them under /opt/beets-plugins.
    cp -r beets_plugins/. $out/share/soulbeet/beets_plugins/

    # Beets config template, following the Dockerfile's sed approach for
    # the light tier (build/tiers/light.env: BEETS_PLUGINS="musicbrainz
    # mbtwopass"), with pluginpath pointed at the Nix store paths instead
    # of the image's /opt and /data locations.
    cp beets_config.yaml $out/share/soulbeet/beets_config.yaml
    sed -i \
      -e 's|^plugins:.*|plugins: musicbrainz mbtwopass|' \
      -e 's|/opt/beets-plugins|'"$out"'/share/soulbeet/beets_plugins|g' \
      -e 's|/data/beets-plugins|'"$out"'/share/soulbeet/beets_plugins|g' \
      $out/share/soulbeet/beets_config.yaml

    # Validate the beets env (extensions import, lap/numpy ABI, bundled
    # plugin loads under the templated light-tier config) at build time.
    PYTHONDONTWRITEBYTECODE=1 HOME="$(mktemp -d)" ${python}/bin/beet \
      -c $out/share/soulbeet/beets_config.yaml version

    # The server resolves `beet` on PATH at startup and runs its python
    # helpers with beet's interpreter, so the beets env must lead PATH.
    # nixpkgs' beet is a compiled ELF with no shebang for the server to
    # parse, hence the explicit BEETS_PYTHON default.
    # Bind loopback by default unless overridden.
    makeWrapper $out/share/soulbeet/server/server $out/bin/soulbeet \
      --prefix PATH : ${
        lib.makeBinPath [
          python
          ffmpeg
          flac
        ]
      } \
      --prefix PYTHONPATH : ${python}/${python.sitePackages} \
      --set-default BEETS_CONFIG "$out/share/soulbeet/beets_config.yaml" \
      --set-default BEETS_PYTHON "${python}/bin/python3" \
      --set-default PORT "9765" \
      --set-default IP "127.0.0.1" \
      --run 'state_dir="''${XDG_STATE_HOME:-$HOME/.local/state}/soulbeet"; mkdir -p "$state_dir/downloads"; export DATABASE_URL="''${DATABASE_URL:-sqlite:$state_dir/soulbeet.db}"; export DOWNLOAD_PATH="''${DOWNLOAD_PATH:-$state_dir/downloads}";'

    runHook postInstall
  '';

  meta = {
    description = "Soulbeet music discovery, download and library tagging server";
    homepage = "https://github.com/terry90/soulbeet";
    license = lib.licenses.mit;
    mainProgram = "soulbeet";
    platforms = [ "x86_64-linux" ];
  };
})
