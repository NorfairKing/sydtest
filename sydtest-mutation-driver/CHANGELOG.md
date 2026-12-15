# Changelog

## [0.4.5.0] - 2026-12-15

### Added

* `--child-capabilities` on `coverage`, `run` and `diff`: how many
  capabilities each child starts with (at least 2), or `linked`.

### Changed

* Coverage and mutation children start with `+RTS -N2` by default, which
  starts them faster on machines with many cores.
* A mutation's budget is now the time a child of its suite takes to start,
  measured by the coverage phase, plus ten times the sum of its covering
  tests' baselines, at least 5 seconds.
  It used to be ten times that sum, at least 30 seconds, which set the budget
  of almost every mutation.
  The start is measured with a mutation active that no site has, for at most
  a minute per run; when a run takes longer, the minute stands in.
* A mutation that overruns its budget is run again once rather than twice, so
  it costs two budgets instead of three.
  An overrun is scored as a kill only when it happened on both attempts, each
  with the whole budget.

### Fixed

* A suite that refuses an RTS flag the driver passes, such as `-M` under
  GHC's default `-rtsopts=some`, no longer has every mutation scored as killed.
  Its children start without that flag, with a warning.

## [0.4.4.0] - 2026-12-12

### Added

* A `build-type` subcommand, which prints the build type Cabal builds a
  package with, also when its cabal file leaves it out.
* A `unit-id` subcommand, which prints the unit id of the only library
  registered in a package database directory, and fails unless there is
  exactly one.

### Changed

* The coverage phase reads coverage as mutation keys and maps them back to ids
  with the manifests, failing when two ids share a key.
  Test suites must be built with `sydtest >= 0.33.5.0`.

## [0.4.3.1] - 2026-12-04

### Changed

* Ported to Cabal 3.14, which is now the minimum supported Cabal version.

## [0.4.3.0] - 2026-10-22

### Fixed

* The per-mutation `[X/Y]` counter counts the mutations that have started,
  instead of naming each mutation's position in the manifest.

  The manifest's order is not the order the mutations are tested in: the
  groups of a run are started most expensive first and run concurrently, so
  the positions arrived in the log out of order and in jumps of hundreds,
  which told a reader nothing about how far along the run was.

* A progress line is no longer cut in half by the end-of-run report.

  The mutation phase block-buffered its progress output, so a line could be
  flushed in two pieces, with the report that is written to stdout landing
  between them.  It is line-buffered now, like the coverage phase.


## [0.4.2.0] - 2026-10-13

### Changed

* The mutation groups of a run are started most expensive first, so that the
  longest-running one is not left to hold a slot on its own at the end.


## [0.4.1.0] - 2026-10-13

### Changed

* A control (no-op) mutation is checked against ten of its covering tests
  rather than against all of them.


## [0.4.0.1] - 2026-10-13

### Changed

* A mutation child is pointed at a directory holding only the mutation it is
  asked about, instead of at the run's whole augmented manifest.


## [0.4.0.0] - 2026-10-01

### Fixed

* `assert-score` no longer fails on a mutation that ran out of time, and nor
  does a `--fail-fast` run.  Such a mutation is a kill again -- mutating a
  loop's exit condition turns it into `while True`, and a suite that never
  finishes is one that noticed -- so there is nothing left to fail on.  See
  sydtest 0.33.0.0.


## [0.3.0.0] - 2026-10-01

### Changed

* A mutation that only overran its budget is given another go, up to three
  attempts.
* A run with a failed control exits non-zero, so its verdict is not cached
  and the run can simply be retried.
* `assert-score` fails on a mutation that ran out of time, and so does a
  `--fail-fast` run.


## [0.2.0.0] - 2026-09-11

### Fixed

* The output of the run that killed a control is kept, so the flaky test behind
  a control failure can be found.



## [0.1.0.0] - 2026-07-16

* First released version.
