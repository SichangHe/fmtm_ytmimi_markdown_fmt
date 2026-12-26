# Changelog

## [Unreleased]

## [0.0.5](https://github.com/SichangHe/fmtm_ytmimi_markdown_fmt/compare/v0.0.4...v0.0.5) - 2026-12-26

### Added
- `Config::is_pandoc` follows Pandoc where it reads text unlike other parsers

### Fixed
- keep the meaning of lists, quotes, tables, footnotes, definitions, links,
    emphasis, HTML, math and LaTeX in many rare cases, see `docs`
- no panics on odd definitions, footnotes and events out of order

### Other
- release by hand only

## [0.0.4](https://github.com/SichangHe/fmtm_ytmimi_markdown_fmt/compare/v0.0.3...v0.0.4) - 2026-04-08

### Fixed

- *(test)* make clippy happy about line width
- *(ci)* bump sccache to avoid failure
- keep wrapped inline code and separators idempotent
- guard newline counting against reversed ranges
- preserve GFM alert markers in blockquotes
- keep nested paragraph softbreak indentation idempotent

### Other

- fix loose list test clippy warning
- allow missing docs in generated spec crates
- how GFM alerts should be handled
- non-idempotent if item body contain inline code

## [0.0.3](https://github.com/SichangHe/fmtm_ytmimi_markdown_fmt/compare/v0.0.2...v0.0.3) - 2024-05-29

### Added
- [**breaking**] Unify external formatters;customizable display math formatting ([#2](https://github.com/SichangHe/fmtm_ytmimi_markdown_fmt/pull/2))

## [0.0.2](https://github.com/SichangHe/fmtm_ytmimi_markdown_fmt/compare/v0.0.1...v0.0.2) - 2024-05-29

### Fixed
- fix last_position check panic on emoji

### Other
- use chars instead of bytes whenever possible&sensible
- add failing emoji test
- make my life easier w/ insta
- minor simplification;investigate math
