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
# Only modules found in 'sourceDirs' or 'overrides' are local; any other
# import is assumed to come from a package.
#
# Apply this to the source directories once and reuse the result for every
# set of roots: each module's imports are then read once, however many
# closures it is in.  Nix does not cache function calls, so reading them per
# closure made evaluation grow with the number of closures times their size.

{ sourceDirs
  # Module name -> file to read that module from instead of 'sourceDirs'.
, overrides ? { }
}:

let
  relativeFileOf = moduleName: builtins.replaceStrings [ "." ] [ "/" ] moduleName + ".hs";

  # Every module under a directory, found by listing it.
  modulesUnder = dir:
    let
      go = prefix: path:
        lib.concatLists (lib.mapAttrsToList
          (entry: type:
            if type == "directory" then go (prefix ++ [ entry ]) (path + "/${entry}")
            else if lib.hasSuffix ".hs" entry
            then [{
              name = lib.concatStringsSep "." (prefix ++ [ (lib.removeSuffix ".hs" entry) ]);
              value = path + "/${entry}";
            }]
            else [ ])
          (builtins.readDir path));
    in
    go [ ] dir;

  # Module name -> file.  'listToAttrs' keeps the first of duplicate names, so
  # an earlier source directory wins, as with GHC's '-i' order.
  files = builtins.listToAttrs (lib.concatMap modulesUnder sourceDirs) // overrides;

  # One line of an import declaration: 'import', then any of '{-# SOURCE #-}',
  # 'safe', 'qualified' and a package name in quotes, then the module name.
  importLine = "import[[:space:]]+([{]-#[[:space:]]*SOURCE[[:space:]]*#-[}][[:space:]]+)?(safe[[:space:]]+)?(qualified[[:space:]]+)?(\"[^\"]*\"[[:space:]]+)?([A-Z][A-Za-z0-9_']*(\\.[A-Z][A-Za-z0-9_']*)*).*";

  # The local imports of each module, as one shared thunk per module.
  localImports = builtins.mapAttrs
    (_: file:
      builtins.filter (moduleName: files ? ${moduleName})
        (lib.concatMap
          (line:
            let m = builtins.match importLine line;
            in if m == null then [ ] else [ (builtins.elemAt m 4) ])
          (lib.splitString "\n" (builtins.readFile file))))
    files;
in
# Roots -> module name -> { file, relativeFile } for their whole closure.
roots:
builtins.listToAttrs (map
  (item: {
    name = item.key;
    value = {
      file = files.${item.key};
      relativeFile = relativeFileOf item.key;
    };
  })
  (builtins.genericClosure {
    startSet = map (key: { inherit key; }) (builtins.filter (m: files ? ${m}) roots);
    operator = item: map (key: { inherit key; }) localImports.${item.key};
  }))
