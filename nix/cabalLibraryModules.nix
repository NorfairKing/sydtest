{ lib }:

# The modules of a package's main library, read from its .cabal file at
# evaluation time.
#
# The mutation check builds one derivation per module, so it needs the module
# list before anything is built.  The plugin's manifest has it too, but only as
# a build output, which would take import-from-derivation to read.  The .cabal
# file is source, so reading it costs nothing.
#
# Only fields of the unnamed 'library' stanza at two spaces of indentation are
# read, as hpack writes them, with values on the field's line or on lines
# indented further.  Fields under a conditional are not seen.  Nothing is lost
# silently because of that: the mutation check asserts at build time that every
# module in the manifest was given a derivation.  A word in a read field that
# is not a module name fails evaluation, so a misreading cannot invent modules.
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

  # A field's value goes on over the lines indented deeper than the field.
  # Whatever comes next at the field's own indentation, another field or a
  # conditional, ends it.
  continuesField = l: builtins.match "[[:space:]]*" l != null || builtins.match "   .*" l != null;
  isComment = l: builtins.match "[[:space:]]*--.*" l != null;
  isModuleName = w: builtins.match "[A-Z][A-Za-z0-9_']*(\\.[A-Z][A-Za-z0-9_']*)*" w != null;

  # The module names given for one field, including its continuation lines.
  fieldValues = field:
    let
      fieldStart = l: builtins.match "  ${field}:(.*)" l;
      fromField = dropWhile (l: fieldStart l == null) stanzaLines;
      firstLine = if fromField == [ ] then [ ] else [ (builtins.head (fieldStart (builtins.head fromField))) ];
      continuation = takeWhile continuesField (lib.drop 1 fromField);
      words = lib.filter (w: w != "")
        (lib.concatMap (l: lib.splitString " " (builtins.replaceStrings [ "," "\t" ] [ " " " " ] l))
          (lib.filter (l: !(isComment l)) (firstLine ++ continuation)));
    in
    map
      (w:
        if isModuleName w then w
        else throw "cabalLibraryModules: ${toString cabalFile} has '${w}' under '${field}', which is not a module name.")
      words;

  autogen = fieldValues "autogen-modules";
in
assert lib.assertMsg (lib.elem "library" lines)
  "cabalLibraryModules: ${toString cabalFile} has no unnamed 'library' stanza.";
lib.filter (m: !(lib.elem m autogen) && !(lib.hasPrefix "Paths_" m))
  (fieldValues "exposed-modules" ++ fieldValues "other-modules")
