# Agent instructions

## Changelog

Every user-visible change (fix, feature, or behaviour change) must be recorded in `CHANGELOG.md`
in the same commit as the change.

- Follow [Keep a Changelog](https://keepachangelog.com/en/1.1.0/): group entries under `### Added`,
  `### Changed`, `### Deprecated`, `### Removed`, `### Fixed` or `### Security`.
- Add the entry under `## [Unreleased]` while work is in progress. When releasing, rename it to the
  new version with the date (`## [x.y.z] - YYYY-MM-DD`) and bump `<Version>` in
  `FuncyDown.Parser/FuncyDown.Parser.fsproj` to match.
- Bug fixes go under `### Fixed`: say what was wrong from the user's point of view, not just what code changed.
- Use semantic versioning: bug fixes bump the patch version, new backwards-compatible features the minor version.

## Tests

- Add a failing test that reproduces a bug before fixing it.
- Run `dotnet test FuncyDown.Parser.Tests` before committing; existing tests must keep passing.
