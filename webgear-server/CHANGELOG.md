# Changelog for webgear-server

## [Unreleased]

### Changed
- Support aeson-2.3

## [1.5.1] - 2026-08-09

### Changed
- Support jose-0.13 (#64)

## [1.5.0] - 2025-07-23

### Changed
- Make FormData backend monadic (breaking change) (#59)

## [1.4.0] - 2025-05-19

### Added
- Support GHC-9.12

### Removed
- Support GHC-9.0, GHC-9.2

## [1.3.1] - 2024-11-24

### Added
- Support GHC-9.10

## [1.3.0] - 2024-06-13

### Changed
- Simplify core API (breaking change) (#47)

## [1.2.0] - 2024-03-18

### Added
- Prerequisite traits (#37)

### Changed
- Removed the dependency on bytestring-conversion package (#38)
- Support for embedding WAI applications in handlers (#36)

## [1.1.1] - 2024-01-01

### Changed
- Updated dependency bounds and GHC versions (#35)

## [1.1.0] - 2023-12-29

### Added
- Streaming responses support (#26)
- Support for cookies (#29)
- Support file uploads (#32)

### Changed
- Redesign APIs for ease of use (breaking change) (#24)
- Switch ServerHandler to a standard monad transformer stack (breaking change) (#27)

## [1.0.5] - 2023-05-04

### Changed
- Update dependency bounds and GHC versions

## [1.0.4] - 2022-08-27

### Changed
- Update dependency bounds and GHC versions

## [1.0.3] - 2022-06-26

### Changed
- Upgrade to latest http-api-data (#10)
- Nix flake based development environment

## [1.0.2] - 2022-06-11

### Changed
- Upgrade to latest GHC versions (#9)

## [1.0.1] - 2022-01-09

### Changed
- Update dependency bounds (#7)

## [1.0.0] - 2022-01-08

### Changed
- New home at https://github.com/haskell-webgear/webgear
- New arrow based API

## [0.2.1] - 2021-01-11

### Changed
- Upgrade to latest version of LTS and deps

## [0.2.0] - 2020-09-11

### Added
- Support GHC 8.10 and 8.6 (#10)
- Added more traits and middlewares (#7)
- Performance benchmarks (#6)
- Set up a website (#13)

### Changed
- A lot of refactorings (#20, #21, #22, #23)

## [0.1.0] - 2020-08-16

### Added
- Support basic traits and middlewares
- Automated tests
- Documentation

[Unreleased]: https://github.com/haskell-webgear/webgear/compare/v1.5.1...HEAD
[1.5.1]: https://github.com/haskell-webgear/webgear/releases/tag/v1.5.1
[1.5.0]: https://github.com/haskell-webgear/webgear/releases/tag/v1.5.0
[1.4.0]: https://github.com/haskell-webgear/webgear/releases/tag/v1.4.0
[1.3.1]: https://github.com/haskell-webgear/webgear/releases/tag/v1.3.1
[1.3.0]: https://github.com/haskell-webgear/webgear/releases/tag/v1.3.0
[1.2.0]: https://github.com/haskell-webgear/webgear/releases/tag/v1.2.0
[1.1.1]: https://github.com/haskell-webgear/webgear/releases/tag/v1.1.1
[1.1.0]: https://github.com/haskell-webgear/webgear/releases/tag/v1.1.0
[1.0.5]: https://github.com/haskell-webgear/webgear/releases/tag/v1.0.5
[1.0.4]: https://github.com/haskell-webgear/webgear/releases/tag/v1.0.4
[1.0.3]: https://github.com/haskell-webgear/webgear/releases/tag/v1.0.3
[1.0.2]: https://github.com/haskell-webgear/webgear/releases/tag/v1.0.2
[1.0.1]: https://github.com/haskell-webgear/webgear/releases/tag/v1.0.1
[1.0.0]: https://github.com/haskell-webgear/webgear/releases/tag/v1.0.0
[0.2.1]: https://github.com/haskell-webgear/webgear-server/compare/v0.2.0...v0.2.1
[0.2.0]: https://github.com/haskell-webgear/webgear-server/compare/v0.1.0...v0.2.0
[0.1.0]: https://github.com/haskell-webgear/webgear-server/releases/tag/v0.1.0
