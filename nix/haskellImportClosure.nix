{ lib }:

# The local modules that some root modules transitively import, found at
# evaluation time by reading the 'import' lines of their source files.
#
# This decides which source files a derivation gets, so it matters which way
# it can be wrong:
#
# - It may find an import that is not really there, from an '#if' branch, a
#   block comment, or a package-qualified import that happens to share a name
#   with a local module.  The derivation then gets a file it does not need,
#   which costs a rebuild when that file changes but nothing else.
# - It may miss a real import.  The file is then not in the derivation, and
#   GHC stops with "Could not find module", as long as no package in the
#   compiler's package set provides a module of the same name.  Callers must
#   keep the packages whose sources they compile out of that set, so that a
#   miss fails instead of silently compiling against another copy.
#
# Only modules found in 'sourceDirs' are local; any other import is assumed to
# come from a package.

{ sourceDirs
, roots
  # Module name -> file to read that module from instead of 'sourceDirs'.
, overrides ? { }
}:

let
  relativeFileOf = moduleName: builtins.replaceStrings [ "." ] [ "/" ] moduleName + ".hs";

  # The file of a local module, or null for a module from a package.
  locate = moduleName:
    if overrides ? ${moduleName}
    then overrides.${moduleName}
    else
      let
        candidates = map (dir: dir + "/${relativeFileOf moduleName}") sourceDirs;
        found = builtins.filter builtins.pathExists candidates;
      in
      if found == [ ] then null else builtins.head found;

  # One line of an import declaration: 'import', then any of '{-# SOURCE #-}',
  # 'safe', 'qualified' and a package name in quotes, then the module name.
  importLine = "import[[:space:]]+([{]-#[[:space:]]*SOURCE[[:space:]]*#-[}][[:space:]]+)?(safe[[:space:]]+)?(qualified[[:space:]]+)?(\"[^\"]*\"[[:space:]]+)?([A-Z][A-Za-z0-9_']*(\\.[A-Z][A-Za-z0-9_']*)*).*";

  importsOf = file:
    lib.concatMap
      (line:
        let m = builtins.match importLine line;
        in if m == null then [ ] else [ (builtins.elemAt m 4) ])
      (lib.splitString "\n" (builtins.readFile file));

  closure = builtins.genericClosure {
    startSet = map (moduleName: { key = moduleName; }) (builtins.filter (m: locate m != null) roots);
    operator = item:
      map (moduleName: { key = moduleName; })
        (builtins.filter (m: locate m != null) (importsOf (locate item.key)));
  };
in
# Module name -> { file, relativeFile }, for every local module in the closure.
builtins.listToAttrs (map
  (item: {
    name = item.key;
    value = {
      file = locate item.key;
      relativeFile = relativeFileOf item.key;
    };
  })
  closure)
