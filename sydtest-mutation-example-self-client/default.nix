{ mkDerivation, base, lib, sydtest, sydtest-discover
, sydtest-mutation-example-self
}:
mkDerivation {
  pname = "sydtest-mutation-example-self-client";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base ];
  testHaskellDepends = [
    base sydtest sydtest-mutation-example-self
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  license = "unknown";
}
