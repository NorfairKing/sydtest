{ mkDerivation, aeson, autodocodec, base, bytestring, Cabal
, containers, genvalidity, genvalidity-containers, genvalidity-path
, genvalidity-sydtest, genvalidity-sydtest-aeson, genvalidity-text
, lib, path, path-io, QuickCheck, safe-coloured-text, sydtest
, sydtest-discover, sydtest-mutation-driver
, sydtest-mutation-runtime, text, typed-process
}:
mkDerivation {
  pname = "sydtest-mutation-driver-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base containers genvalidity genvalidity-containers genvalidity-path
    genvalidity-text QuickCheck sydtest-mutation-driver text
  ];
  testHaskellDepends = [
    aeson autodocodec base bytestring Cabal containers
    genvalidity-sydtest genvalidity-sydtest-aeson path path-io
    safe-coloured-text sydtest sydtest-mutation-driver
    sydtest-mutation-runtime text typed-process
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  description = "Generators and tests for sydtest-mutation-driver's config types";
  license = "unknown";
}
