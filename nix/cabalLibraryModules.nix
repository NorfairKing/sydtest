{ lib }:

# The modules of a package's main library, read from its .cabal file at
# evaluation time.
#
# The mutation check builds one derivation per module, so it needs the module
# list before anything is built.  The plugin's manifest has it too, but only as
# a build output, which would take import-from-derivation to read.  The .cabal
# file is source, so reading it costs nothing.
#
# Only the layout hpack writes is understood: fields of the unnamed 'library'
# stanza at two spaces of indentation, values on the following lines.  Fields
# under a conditional are not seen.  Nothing is lost silently because of that:
# the mutation check asserts at build time that every module in the manifest
# was given a derivation.
#
# Generated modules are left out, because they have no source to mutate:
# those under 'autogen-modules', and Cabal's Paths_ module, which hpack lists
# under 'other-modules' only.

cabalFile:

let
  # The elements before the first one that satisfies 'stop', and the rest.
  splitAtFirst = stop: xs:
    let i = lib.lists.findFirstIndex stop (builtins.length xs) xs;
    in { before = lib.take i xs; rest = lib.drop i xs; };
  takeWhile = p: xs: (splitAtFirst (x: !(p x)) xs).before;
  dropWhile = p: xs: (splitAtFirst (x: !(p x)) xs).rest;

  lines = lib.splitString "\n" (builtins.readFile cabalFile);

  # The lines of the main library stanza: from 'library' up to the next line
  # that starts in the first column.
  stanzaLines =
    let
      afterHeader = lib.drop 1 (dropWhile (l: l != "library") lines);
      startsStanza = l: l != "" && builtins.match "[[:space:]].*" l == null;
    in
    takeWhile (l: !(startsStanza l)) afterHeader;

  # The words given for one field, including its continuation lines.
  fieldValues = field:
    let
      fieldStart = l: builtins.match "  ${field}:(.*)" l;
      otherFieldStart = l: builtins.match "  [a-zA-Z-]+:.*" l != null;
      fromField = dropWhile (l: fieldStart l == null) stanzaLines;
      firstLine = if fromField == [ ] then [ ] else [ (builtins.head (fieldStart (builtins.head fromField))) ];
      continuation = takeWhile (l: !(otherFieldStart l)) (lib.drop 1 fromField);
    in
    lib.filter (w: w != "")
      (lib.concatMap (l: lib.splitString " " (builtins.replaceStrings [ "," "\t" ] [ " " " " ] l))
        (firstLine ++ continuation));

  autogen = fieldValues "autogen-modules";
in
assert lib.assertMsg (lib.elem "library" lines)
  "cabalLibraryModules: ${toString cabalFile} has no unnamed 'library' stanza.";
lib.filter (m: !(lib.elem m autogen) && !(lib.hasPrefix "Paths_" m))
  (fieldValues "exposed-modules" ++ fieldValues "other-modules")
