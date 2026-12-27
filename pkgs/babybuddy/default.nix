{
  lib,
  stdenv,
  callPackage,
  fetchFromGitHub,
  makeWrapper,
  python3,
}:

let
  missing = callPackage ./python-packages.nix { };

  pythonEnv = python3.withPackages (
    ps:
    (with ps; [
      boto3
      dj-database-url
      django
      django-axes
      django-cors-headers
      django-filter
      django-import-export
      django-ipware
      django-storages
      django-taggit
      django-widget-tweaks
      djangorestframework
      faker
      gunicorn
      inflection
      pillow
      plotly
      python-dotenv
      pyyaml
      tablib
      uritemplate
      whitenoise
    ])
    ++ lib.attrValues (lib.filterAttrs (_: lib.isDerivation) missing)
  );
in
stdenv.mkDerivation (finalAttrs: {
  pname = "babybuddy";
  version = "2.11.0";

  src = fetchFromGitHub {
    owner = "babybuddy";
    repo = "babybuddy";
    tag = "v${finalAttrs.version}";
    hash = "sha256-LAyfL9/yoc55jup3+2jXynkFgM6zojLlpkGBPTVjzBE=";
  };

  # Upstream keeps uploads beside the code, and always creates admin/admin.
  postPatch = ''
    substituteInPlace babybuddy/settings/base.py --replace-fail \
      'MEDIA_ROOT = os.path.join(BASE_DIR, "media")' \
      'MEDIA_ROOT = os.environ.get("MEDIA_ROOT") or os.path.join(BASE_DIR, "media")'
    substituteInPlace babybuddy/management/commands/migrate.py \
      --replace-fail 'from django.contrib.auth import get_user_model' \
        'import os

    from django.contrib.auth import get_user_model' \
      --replace-fail '"admin", password="admin"' \
        'os.environ.get("INITIAL_ADMIN_USERNAME") or "admin",
                    password=os.environ.get("INITIAL_ADMIN_PASSWORD") or "admin",'
  '';

  nativeBuildInputs = [ makeWrapper ];

  dontBuild = true;

  # nixpkgs' library versions differ from upstream's pins, so run its tests.
  doCheck = true;
  checkPhase = ''
    runHook preCheck
    ${pythonEnv.interpreter} manage.py test \
      --settings=babybuddy.settings.test --parallel auto
    runHook postCheck
  '';

  # The compiled CSS, JavaScript, and static file manifest are in the source.
  installPhase = ''
    runHook preInstall
    app=$out/share/babybuddy
    mkdir -p $app
    cp -r api babybuddy core dashboard locale reports static manage.py LICENSE $app/
    ${pythonEnv.interpreter} -m compileall -q $app

    # Some template paths are relative to the working directory.
    makeWrapper ${pythonEnv.interpreter} $out/bin/babybuddy-manage \
      --chdir $app \
      --set-default DJANGO_SETTINGS_MODULE babybuddy.settings.base \
      --add-flags $app/manage.py
    makeWrapper ${lib.getExe' pythonEnv "gunicorn"} $out/bin/babybuddy \
      --chdir $app \
      --set-default DJANGO_SETTINGS_MODULE babybuddy.settings.base \
      --add-flags babybuddy.wsgi:application
    runHook postInstall
  '';

  meta = {
    description = "Tracks sleep, feedings, diaper changes, and more for babies";
    homepage = "https://github.com/babybuddy/babybuddy";
    changelog = "https://github.com/babybuddy/babybuddy/releases/tag/v${finalAttrs.version}";
    license = lib.licenses.bsd2;
    mainProgram = "babybuddy";
    platforms = lib.platforms.unix;
  };
})
