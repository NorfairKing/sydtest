{ haskellPackages, runCommand, lib }:

# Evaluation check: addManifest must refuse optimisation flags that would make
# the instrumented build optimise with full laziness on, and accept the rest.
#
# Full laziness floats mutation sites into top-level thunks, so coverage
# collection would quietly attribute each site to only the first test that
# reaches it.  Nothing downstream fails loudly on that: it shows up as
# surviving or uncovered mutations, which look like weak tests.

let
  inherit (haskellPackages.sydtest) addManifest;

  accepts = flags:
    (builtins.tryEval
      (addManifest { optimisationFlags = flags; } haskellPackages.sydtest-mutation-example).drvPath).success;

  expected = {
    "-O0" = true;
    "-O1 -fno-full-laziness" = true;
    "-O2 -fno-full-laziness" = true;
    "-O1 -fno-full-laziness -O0" = true;
    "-O0 -ffull-laziness" = true;
    "" = false;
    "-O1" = false;
    "-O" = false;
    "-O2 -fno-full-laziness -ffull-laziness" = false;
  };

  actual = lib.mapAttrs (flags: _: accepts (lib.filter (f: f != "") (lib.splitString " " flags))) expected;

  render = results: lib.concatStringsSep "\n"
    (lib.mapAttrsToList (flags: ok: "'${flags}': ${if ok then "accepted" else "refused"}") results);
in
runCommand "mutation-optimisation-flags" { } (
  if actual == expected then ''
    echo "PASS: addManifest accepts and refuses the expected optimisation flags"
    touch $out
  '' else ''
    echo "FAIL: addManifest's optimisation flag assertions changed."
    echo "Expected:"
    echo ${lib.escapeShellArg (render expected)}
    echo "Actual:"
    echo ${lib.escapeShellArg (render actual)}
    exit 1
  ''
)
