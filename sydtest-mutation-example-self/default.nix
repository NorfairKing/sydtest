{ mkDerivation, base, lib, sydtest, sydtest-discover }:
mkDerivation {
  pname = "sydtest-mutation-example-self";
  version = "0.0.0.0";
  src = ./.;
  isLibrary = true;
  isExecutable = true;
  libraryHaskellDepends = [ base ];
  executableHaskellDepends = [ base ];
  testHaskellDepends = [ base sydtest ];
  testToolDepends = [ sydtest-discover ];
  homepage = "https://github.com/NorfairKing/sydtest#readme";
  license = "unknown";
  mainProgram = "sydtest-mutation-example-self";
}
