# Changelog

## [0.3.1.0] - 2026-12-15

### Added

* `Test.Syd.Mutation.KeySet`, a set of `Int`s that many threads can insert
  into at once.

### Changed

* `collectCoverage` records coverage in a `KeySet` instead of an
  `IORef IntSet`, so evaluating a site that is already covered costs a hash
  and usually one array read instead of a walk down an `IntSet`.

## [0.3.0.1] - 2026-12-15

### Changed

* `ifMutation` is cheaper to evaluate, both while collecting coverage and
  while a mutation is active.
  It reads one `IORef` instead of two, allocates no thunk for its result, and
  uses `unsafeDupablePerformIO` instead of `unsafePerformIO`.

## [0.3.0.0] - 2026-12-12

### Changed

* `ifMutation` takes a `MutationKey`, an integer computed from the id by
  `mutationKey`, instead of the `MutationId` itself.
  Comparing and recording string ids on every evaluation of an instrumented
  expression made coverage collection several times slower than a plain run.
* `TestCoverageMap` holds the keys of the covered sites instead of their ids.

### Added

* `MutationKey`, `mutationKey` and `collectCoverage`.
* `mutationKeyIndex` and `MutationKeyCollision`, which map keys back to ids
  and refuse two ids that share a key.

### Removed

* `activeMutation`, `coverageSlot` and `withCoverageSlot`.
  Use `setActiveMutation` and `collectCoverage`.

## [0.2.0.1] - 2026-12-04

### Fixed

* Builds with GHC versions before 9.10, whose Prelude does not export `foldl'`.

## [0.2.0.0] - 2026-10-01

### Removed

* `runFoundFailure`.  It existed only because a timed-out mutation could
  abort a fail-fast run that the driver then reported as finished, and a
  timeout no longer stops a run at all.


## [0.1.2.0] - 2026-10-01

### Added

* `runSoundness`, for whether a run measured what it set out to measure, and
  `runFoundFailure`, for whether it found anything that fails it.


## [0.1.1.0] - 2026-07-29

### Fixed

* `writeManifestTxtFile` now writes UTF-8.  It wrote through a binary handle
  with `hPutStr`, which truncates every `Char` to its low byte, so any
  non-ASCII character in a rendered source line came out as a different
  character (`…` as `&`) or as an invalid UTF-8 byte.  The `.json` manifest
  was unaffected, as is the driver's `report.txt`, which already encoded
  explicitly.

## [0.1.0.0] - 2026-07-16

* First released version.
