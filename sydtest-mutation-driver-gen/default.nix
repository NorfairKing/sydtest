{ mkDerivation, base, bytestring, Cabal, containers, genvalidity
, genvalidity-containers, genvalidity-path, genvalidity-sydtest
, genvalidity-text, lib, path, path-io, QuickCheck
, safe-coloured-text, sydtest, sydtest-discover
, sydtest-mutation-driver, sydtest-mutation-runtime, text, unix
}:
mkDerivation {
  pname = "sydtest-mutation-driver-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-containers genvalidity-path
    genvalidity-text path QuickCheck sydtest-mutation-driver unix
  ];
  testHaskellDepends = [
    base bytestring Cabal containers genvalidity-sydtest path path-io
    QuickCheck safe-coloured-text sydtest sydtest-mutation-driver
    sydtest-mutation-runtime text
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  description = "Generators and tests for sydtest-mutation-driver's config types";
  license = "unknown";
}
