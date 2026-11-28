# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/2.0.0/), and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

## [0.2.0] - 2026-11-28

### Added

- Durations that combine units, like `2h13m`.

### Changed

- Durations are shown the same way, like `1h30m` instead of `90m`.

## [0.1.1] - 2026-11-28

### Added

- A man page: `man timebox`.

## [0.1.0] - 2026-11-28

### Added

- `timebox start` and `timebox stop`, with durations like `90s`, `15m` or `2h`.
- `timebox daemon`, which plays a sound when time is up.
- `$XDG_RUNTIME_DIR/timebox/current`, so your shell prompt can show the running box.
- A systemd user service for running the daemon.
- `--help` and `--version`.

[Unreleased]: https://github.com/aldemeery/timebox/compare/v0.2.0...HEAD
[0.2.0]: https://github.com/aldemeery/timebox/compare/v0.1.1...v0.2.0
[0.1.1]: https://github.com/aldemeery/timebox/compare/v0.1.0...v0.1.1
[0.1.0]: https://github.com/aldemeery/timebox/releases/tag/v0.1.0
