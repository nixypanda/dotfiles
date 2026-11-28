{
  lib,
  buildGoModule,
  fetchFromGitHub,
}:

buildGoModule rec {
  pname = "hledger-lsp";
  version = "0.3.2";

  src = fetchFromGitHub {
    owner = "juev";
    repo = "hledger-lsp";
    tag = "v${version}";
    hash = "sha256-i1mYxvt2nxeCzlSkm9wmpT7Sla6XGL2m+ZG7jwh4DN8=";
  };

  vendorHash = "sha256-imF6wCMC+5J94TQjZU0SXOwlw5SR/EB60GeYVS3O/iA=";

  subPackages = [ "cmd/hledger-lsp" ];

  ldflags = [
    "-s"
    "-w"
    "-X=main.Version=${version}"
  ];

  meta = {
    description = "Language Server Protocol implementation for hledger journal files";
    homepage = "https://github.com/juev/hledger-lsp";
    license = lib.licenses.mit;
    mainProgram = "hledger-lsp";
  };
}
