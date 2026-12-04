# WRITE-AID™ 0.1.0 — Technical specification

This document summarizes the v0.1.0 implementation contract. For installation, commands, option names, and known limitations, see [README.md](README.md).

## Scope and invariants

- GNU Emacs 29.1+, Emacs Lisp, GPL-3.0-or-later, no third-party runtime dependencies. The package is offline and format-agnostic. It does not alter source text or save source files as part of analysis, storage, session tracking, or manuscript management.
- A manuscript is a named, ordered collection of 1–32 unique local regular text files. Any number of manuscripts may be defined, one active at a time. A file can belong to multiple manuscripts. Canonical identities prevent duplicates; paths under the home directory can be stored with `~/`.
- Creation, renaming, selection, addition, removal, reordering, navigation, deletion of definitions, and statistical refresh are interactive. Deleting a definition does not delete source files. Analysis prefers visiting buffers (including unsaved text); otherwise files are read invisibly. Unavailable sources produce warnings and incomplete totals rather than aborting available analysis.

## Statistics and analysis

| Area | v0.1 behavior |
|---|---|
| General | Buffer, region, file, chapter, and manuscript statistics report decoded characters, characters without Unicode whitespace, characters without whitespace and literal periods, words, unique words, mean token length, logical lines, and paragraphs. Use one Unicode letter/digit tokenizer with internal apostrophes and hyphens and case normalization; no stemming. |
| Publishing | Pages = characters / 1,800; author's sheets = characters / 40,000; reading minutes = words / 250. Divisors are configurable; publishing precision defaults to two decimal places for display only. |
| Paragraphs | Nonempty blocks separated by blank or whitespace-only lines. Report totals, mean words and mean characters, with navigation to the shortest and longest by character length. Empty input must not cause division by zero. |
| Chapters | Customizable whole-line, case-insensitive patterns default to `Chapter` and `Глава` with Arabic and Roman numerals and optional titles. Spans start at the heading and never cross files. Label leading text as a preamble, or use the filename for a headingless file. The navigable index shows order, source, characters, words, publishing estimates, reading time, and share of the manuscript. |
| Vocabulary | Report occurrences, percent of all tokens, and type-token ratio (unique normalized tokens / total). Frequency or alphabetical sort, configurable length/count filters and result limit (100), and optional English/Russian stopwords (off by default for frequency). TTR depends on text length. |
| Repetitions | On demand, within a configurable 120-word window with 3 occurrences and 4-character minimum by default. Optional stopwords, merged overlapping warnings, source/location links; no automated edits. |
| Dialogue | Heuristic share of non-whitespace characters in paired straight quotes, curly quotes, guillemets, and em-dash dialogue paragraphs; count the union of spans. Display dialogue and nondialogue shares. |

## Tracking and privacy

- Sessions are explicitly started, pausable, resumable, and endable. Attribute insertions and deletions (including changes from replacements, undo/redo, and paste) only to manuscript buffers while recording. Store timestamps, wall-clock and active time, inserted/deleted/net characters, starting/ending/net words, per-active-minute rates, and edited files. Active time excludes gaps longer than the configurable threshold (300 seconds by default) and breaks at pauses. Insertions do not measure original writing.
- The history persists by stable manuscript ID and shows chronological records (newest first by default), totals, average net character growth per session, and average velocity. Save an open session on normal exit; periodically checkpoint it and recover a stale checkpoint at most once.
- Goals are optional positive character or word targets tracked across the whole manuscript. Users can set/update/clear them. Track current, target, completion (including over 100%), remaining, and a progress indicator.
- Snapshots are manual, persistent records of time, identity, manuscript, total characters and words, pages, author's sheets, unique words, file count, chapter count, and per-file characters/words. They contain no manuscript text. Compare two snapshots or a snapshot and live totals; report absolute/percentage changes and distinguish comparable, added, removed, and unavailable files.

## Interface, storage, and release checks

- Provide local `write-aid-mode` and optional `global-write-aid-mode`, an optional buffer/manuscript publishing indicator, and an opt-in `C-c w` prefix that respects existing bindings. The active manuscript dashboard and dedicated analysis/history views use standard read-only Emacs buffers, refresh and quit actions, and file/analysis navigation. Buffer and region analysis do not require a manuscript.
- Do not scan manuscripts on each keystroke. Use buffer ticks and file metadata for caches, idle updates for manuscript character estimates, and explicitly requested expensive analysis. Remove live hooks and timers when their mode, buffer, or session ends.
- Store validated, non-executable JSON under a configurable directory rooted by default at `user-emacs-directory`. Use atomic replacement where practical; refuse to overwrite malformed metadata. Renaming a manuscript does not change its ID or disconnect stored history or snapshots.
- Acceptance: load in a clean supported Emacs, exercise the workflows (including unsaved text, unavailable files, and persisted records), and pass ERT on counting, manuscripts, chapters, analysis, sessions, snapshots, persistence, and UI. Tests must use temporary metadata directories. Provide a local installation guide and a changelog starting at 0.1.0.
- Non-goals include AI, APIs, grammar/spelling engines, rewriting, networking, collaboration, publication export, document rendering, citations, external databases, Git integration, required document modes, and automatic source edits.
