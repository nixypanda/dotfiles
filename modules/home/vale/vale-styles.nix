{ pkgs }:
# Vale expects vocabulary files to exist, so create empty Base ones.
pkgs.runCommand "vale-styles"
  {
    buildInputs = with pkgs.valeStyles; [
      alex
      proselint
      write-good
    ];
  }
  ''
    mkdir -p $out/config/vocabularies/Base
    touch $out/config/vocabularies/Base/accept.txt
    touch $out/config/vocabularies/Base/reject.txt
    for pkg in $buildInputs; do
      cp -rs "$pkg/share/vale/styles/"* "$out/"
    done
  ''
