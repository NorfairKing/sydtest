{ mkDerivation, aeson, base, bytestring, containers
, cryptohash-sha256, genvalidity, genvalidity-bytestring
, genvalidity-containers, genvalidity-path, genvalidity-sydtest
, genvalidity-sydtest-aeson, genvalidity-text, lib, path, path-io
, QuickCheck, safe-coloured-text, sydtest, sydtest-discover
, sydtest-mutation-driver, sydtest-mutation-runtime, text
}:
mkDerivation {
  pname = "sydtest-mutation-driver-gen";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [
    base genvalidity genvalidity-containers genvalidity-path
    genvalidity-text sydtest-mutation-driver
  ];
  testHaskellDepends = [
    aeson base bytestring containers cryptohash-sha256
    genvalidity-bytestring genvalidity-sydtest
    genvalidity-sydtest-aeson path path-io QuickCheck
    safe-coloured-text sydtest sydtest-mutation-driver
    sydtest-mutation-runtime text
  ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  description = "Generators and tests for sydtest-mutation-driver's config types";
  license = "unknown";
}
