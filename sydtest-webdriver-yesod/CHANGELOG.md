# Changelog

## [0.0.2.0] - 2026-12-21

### Added

* `waitForRoute`, to wait for a route and get something out of it.

### Changed

* `currentRouteShouldBe` now waits for the route to become the expected one, because a command such as clicking a submit button can return before the browser has navigated.

## [0.0.1.0] - 2025-12-29

### Added

* Support for adding Yesod Middlewares to your Yesod application within testing

## [0.0.0.1] - 2023-02-18

* `currentRouteShouldBe` for route assertions
* `getLinkTextI`, `findElemByLinkTextI`, `findElemByPartialLinkTextI`, `findElemByButtonTextI` for clicking internationalised links and buttons.
