{ mkDerivation, base, containers, lib }:
mkDerivation {
  pname = "sydtest-mutation-core";
  version = "0.1.0.0";
  src = ./.;
  libraryHaskellDepends = [ base containers ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  description = "The part of sydtest's mutation runtime that instrumented code links against";
  license = "unknown";
}
