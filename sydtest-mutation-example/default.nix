{ mkDerivation, base, containers, lib, mtl, template-haskell }:
mkDerivation {
  pname = "sydtest-mutation-example";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base containers mtl template-haskell ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  license = "unknown";
}
