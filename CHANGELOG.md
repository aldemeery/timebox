# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/2.0.0/), and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Added

- `timebox start` and `timebox stop`, with durations like `90s`, `15m` or `2h`.
- `timebox daemon`, which plays a sound when time is up.
- `$XDG_RUNTIME_DIR/timebox/current`, so your shell prompt can show the running box.
- A systemd user service, so the daemon starts when you log in.
- `--help` and `--version`.
