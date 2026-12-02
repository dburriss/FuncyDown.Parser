# Changelog

All notable changes to this project are documented in this file.
The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/).

## [Unreleased]

## [0.1.2] - 2026-12-02

### Fixed

- A nested list no longer makes `Document.parse` swallow the rest of the document. Lists now end at the first line that is not a list item.
- Lists accept `-` and `+` bullets, multi-digit ordered markers, and space (2/4) or tab indentation.
- The plain text parser no longer consumes to the end of input, so unrecognised lines no longer hide the elements after them.

## [0.1.0] - 2026-12-01

### Changed

- Drop .NET 5 support
