{ mkDerivation, async, base, bytestring, containers
, fast-myers-diff, lib, mtl, opt-env-conf-test, path, path-io
, QuickCheck, random, safe-coloured-text, stm, sydtest
, sydtest-discover, sydtest-mutation-core, sydtest-mutation-runtime
, text, time, vector
}:
mkDerivation {
  pname = "sydtest-test";
  version = "0.0.0.0";
  src = ./.;
  libraryHaskellDepends = [ base ];
  testHaskellDepends = [
    async base bytestring containers fast-myers-diff mtl
    opt-env-conf-test path path-io QuickCheck random safe-coloured-text
    stm sydtest sydtest-mutation-core sydtest-mutation-runtime text
    time vector
  ];
  testToolDepends = [ sydtest-discover ];
  doHaddock = false;
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  license = "unknown";
}
