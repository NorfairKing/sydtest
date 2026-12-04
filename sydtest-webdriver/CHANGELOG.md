# Changelog

## [0.1.0.0] - 2026-12-04

### Added

* `WebdriverSessionStartFailed`, thrown with the server's response when a session cannot be started.

### Changed

* Compatibility with `webdriver >=0.15`.
* `WebdriverTestEnv` now holds a `webdriverTestEnvDriver` and `webdriverTestEnvCapabilities` instead of a `webdriverTestEnvConfig`.
* `WebdriverTestM` now has a `MonadUnliftIO` instance instead of `MonadBaseControl IO` and `MonadBase IO`.

## [0.0.0.1] - 2022-11-18

* `--hide-scrollbars` for the chrome session by default.
