{ src, python3Packages, ... }:
python3Packages.buildPythonPackage {
  pname = "ropify";
  version = "0-unstable-${builtins.substring 0 7 src.rev}";
  inherit src;

  pyproject = true;

  dontCheckRuntimeDeps = true;

  nativeBuildInputs = with python3Packages; [
    setuptools
    wheel
  ];

  propagatedBuildInputs = with python3Packages; [
    click
    rope
    setuptools
  ];
}
