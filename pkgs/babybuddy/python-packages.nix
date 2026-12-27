# Dependencies of Baby Buddy that nixpkgs lacks.
{
  lib,
  python3Packages,
}:

let
  inherit (python3Packages) buildPythonPackage fetchPypi;
in
{
  django-dbsettings = buildPythonPackage rec {
    pname = "django-dbsettings";
    version = "1.4.0";
    pyproject = true;

    src = fetchPypi {
      pname = "django_dbsettings";
      inherit version;
      hash = "sha256-aXGS/m7X+RTgkMcf7iLyl3KEKc3oGpnbwLkrcfqwRjU=";
    };

    build-system = [ python3Packages.setuptools ];
    dependencies = [ python3Packages.django ];

    # Importing it needs configured Django settings; Baby Buddy's tests cover it.
    doCheck = false;

    meta = {
      description = "Application settings whose values can be updated while a project is running";
      homepage = "https://github.com/zlorf/django-dbsettings";
      license = lib.licenses.bsd3;
    };
  };

  django-imagekit = buildPythonPackage rec {
    pname = "django-imagekit";
    version = "6.1.1";
    pyproject = true;

    src = fetchPypi {
      pname = "django_imagekit";
      inherit version;
      hash = "sha256-PSVMFj/aGusWPqLHk5n5iSwSoMLOiBBZ5FCtf+kwoBc=";
    };

    build-system = [ python3Packages.setuptools ];
    dependencies = with python3Packages; [
      django
      django-appconf
      pilkit
    ];

    doCheck = false;

    meta = {
      description = "Automated image processing for Django models";
      homepage = "https://github.com/matthewwithanm/django-imagekit";
      license = lib.licenses.bsd3;
    };
  };

  django-qr-code = buildPythonPackage rec {
    pname = "django-qr-code";
    version = "4.2.0";
    pyproject = true;

    src = fetchPypi {
      pname = "django_qr_code";
      inherit version;
      hash = "sha256-kC1GP6LeleT8vn1cmbHQ8M1eJheh1ZmlE5W1n2HTbCE=";
    };

    build-system = [ python3Packages.setuptools ];
    dependencies = with python3Packages; [
      django
      pydantic
      segno
    ];

    doCheck = false;

    meta = {
      description = "QR code rendering for Django templates";
      homepage = "https://github.com/dprog-philippe-docourt/django-qr-code";
      license = lib.licenses.bsd3;
    };
  };
}
