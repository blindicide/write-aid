# WRITE-AID™

WRITE-AID is an offline writing toolkit for **GNU Emacs 29.1 or later**. It measures manuscripts, helps you navigate chapters and inspect vocabulary, and keeps a local record of writing sessions, goals, and statistical snapshots. It does not edit your prose, require a particular major mode, or send data anywhere. There are no third-party runtime dependencies. Licensed under [GPL-3.0-or-later](LICENSE).

## Install and try it

Keep the `.el` files together in a local directory. Add that directory to your Emacs load path in your init file and load the package:

```elisp
(add-to-list 'load-path (expand-file-name "~/newprojects/write-aid/"))
(require 'write-aid)
```

In any prose buffer, use `M-x write-aid-buffer-statistics`. Select text first to analyze just the region; `M-x write-aid-region-statistics` explicitly requires a selection. Neither command needs a manuscript or the minor mode.

Use `M-x write-aid-mode` to toggle the buffer-local publishing indicator. To enable it automatically in text modes and local file-visiting Fundamental mode buffers, add `(global-write-aid-mode 1)` after `require`. `C-c w` shortcuts are off by default. You can enable them and customize the indicator like this:

```elisp
(setopt write-aid-enable-keybindings t
        write-aid-mode-line-scope 'buffer ; or 'manuscript
        write-aid-reading-speed 275)
```

WRITE-AID only claims `C-c w` if the prefix is free. All commands are available through `M-x` regardless of mode or keybindings.

## Manage a manuscript

1. Run `M-x write-aid-manuscript-manager`, choose **Create**, and supply a name and a first file. The new manuscript becomes active.
2. Choose **Add file** to append another existing local text file. You can add files from different directories, up to 32 unique files per manuscript. Use **Reorder files** to move a file to a numbered position starting at 1. This also changes chapter order.
3. Use **Remove file** to remove a file entry, or **Delete definition** to remove a manuscript. Neither deletes text on disk. A manuscript must retain at least one file. Select a different manuscript by activating its name; `*` marks the active definition.
4. Open **Dashboard**. It shows manuscript totals, publishing estimates, reading time, paragraphs, dialogue, goal progress, session history, and links to the source files and dedicated analysis views. Use `g` to refresh, `TAB` / `S-TAB` to move between buttons, `RET` to activate a button, and `q` to quit a view.

Statistics prefer the contents of open visiting buffers, including unsaved edits; otherwise they read files from disk without opening visible buffers. Missing, unreadable, or unsupported sources are listed as unavailable; totals then reflect only available sources and are marked incomplete. WRITE-AID does not save manuscript buffers as part of analysis.

### Counts, chapters, and vocabulary

- **Characters** are decoded Emacs characters, not bytes or visual glyphs. Total characters include whitespace, punctuation, and line breaks. The other totals exclude Unicode whitespace or both whitespace and literal periods. Emacs normally decodes CRLF to one newline. Blank lines (including whitespace-only lines) separate paragraphs; follow the shortest and longest paragraph links to see them in context.
- **Publishing estimates** divide total characters by **1,800** for manuscript pages and by **40,000** for author's sheets (авторских листов). These are accounting units, not print-layout page counts. Displayed values use two decimal places by default; calculations use unrounded values. Reading time divides word count by the configured words per minute (250 by default).
- **Chapters** default to complete case-insensitive `Chapter` or `Глава` heading lines with Arabic or Roman numerals and optional titles after `:` or `.`. A chapter includes its heading. Text before the first heading is a separate **Preamble**; a file without headings gets a chapter named after the file. The chapter index follows manuscript file order and includes each section's share of available manuscript characters. Select a title to jump to it, or use its **Statistics**, **Frequency**, and **Repetitions** buttons.
- **Vocabulary** uses the same Unicode tokenizer everywhere. It counts letters and decimal digits, preserves combining marks within words, and accepts internal apostrophes and hyphens, as in `don't`, `well-being`, and `Санкт-Петербург`. Frequency counts are case-normalized, not stemmed or lemmatized. The default table keeps common words, sorts by occurrences, and shows up to 100 entries. Sorting and filters do not change the percentage denominator: it is always the total number of tokens. The type-token ratio (TTR) is unique tokens divided by all tokens; it depends on text length and is not a writing-quality score.
- **Repetitions** look for nearby repeats on demand. The defaults are 3 occurrences of a word of at least 4 characters in a 120-word window, with stopword exclusion on. Results give approximate locations and links, not automatic replacements. Windows do not cross file boundaries. Use a chapter's button to keep a search within that chapter.
- **Dialogue** is a heuristic share of non-whitespace characters, based on paired straight quotes, curly quotes, guillemets, and paragraphs starting with an em dash. Overlapping spans are counted only once. The result includes delimiters and may classify quotations, thoughts, or nearby narration as dialogue. It does not parse a document format or infer who is speaking.

From an editing buffer, `M-x write-aid-word-frequency` and `M-x write-aid-repetitions` analyze the selection if present, or the whole buffer. From the dashboard, use its manuscript analysis buttons. With `C-u` before either command, you can explicitly select a region, buffer, file, chapter, or manuscript.

### Writing sessions and goals

Open **Session controls** on the dashboard or run `M-x write-aid-session`. Choose **Start session**, write in the active manuscript's files, and use **End session** to save the results. **Pause** suspends edit attribution; **Resume** starts a fresh activity interval. End an open session before switching manuscripts.

The session records wall time separately from active time. Active time sums gaps between consecutive attributed edits only when the gap is at most five minutes by default. One isolated edit may therefore produce zero active time. Inserted and deleted character totals include replacements, paste, undo, and redo; they are not measures of original writing. Starting and ending word counts measure the entire available manuscript at those times, so their difference can also reflect changes while paused, edits made outside Emacs, or a change in the manuscript's file list.

Use **History** or `M-x write-aid-session-history` for newest-first results, individual session details, and aggregate counts and rates. Add `C-u` to show all manuscripts. Open sessions checkpoint once a minute by default and close on normal Emacs exit. After an unexpected exit, the next session start or history load recovers the last checkpoint once. A checkpoint stores metrics, not unsaved manuscript contents.

Use **Set goal** in the dashboard or `M-x write-aid-set-goal` to set or replace a target in characters or words. Progress can exceed 100%; the remaining amount never goes below zero. Use **Clear goal** or `M-x write-aid-clear-goal` to remove it.

### Snapshots

Run `M-x write-aid-create-snapshot` or use **Create snapshot** in `M-x write-aid-snapshots`. A snapshot stores totals and per-file counts, never a copy of the text. Select an entry to see its recorded values. Choose **Compare** in the snapshot list or run `M-x write-aid-compare-snapshots` to choose a baseline and compare it with another snapshot or current statistics. Comparisons show absolute and percentage changes, per-file changes, and added, removed, or unavailable files. A zero baseline is shown as `n/a` for percentage change. To see snapshots for all manuscripts, including deleted definitions, use `C-u M-x write-aid-snapshots`.

## Command reference

| Optional shortcut | `M-x` command | Action |
|---|---|---|
| `C-c w d` | `write-aid-dashboard` | Show the active manuscript dashboard |
| `C-c w b` | `write-aid-buffer-statistics` | Analyze the buffer or selection |
| `C-c w m` | `write-aid-manuscript-manager` | Manage manuscripts and their files |
| `C-c w c` | `write-aid-chapter-index` | Browse chapters and jump to a heading |
| `C-c w f` | `write-aid-word-frequency` | Show the frequency table |
| `C-c w r` | `write-aid-repetitions` | Run local repetition analysis |
| `C-c w s` | `write-aid-session` | Show the current session and its controls |
| `C-c w h` | `write-aid-session-history` | Show recorded sessions and totals |
| `C-c w p` | `write-aid-set-goal` | Set or update the manuscript goal |
| `C-c w n` | `write-aid-create-snapshot` | Take a statistical snapshot |

Other direct commands (add the `write-aid-` prefix):

- **Manuscripts and files:** `create-manuscript`, `select-manuscript`, `rename-manuscript`, `delete-manuscript`, `add-file`, `remove-file`, `reorder-file`, `list-files`, `open-file`, `refresh-statistics`.
- **Analysis:** `region-statistics`, `file-statistics`, `chapter-statistics`, `refresh-view`.
- **Tracking:** `start-session`, `pause-session`, `resume-session`, `end-session`, `clear-goal`, `snapshots`, `compare-snapshots`, `compare-snapshot-to-current`.

## Customize

Use `M-x customize-group RET write-aid RET`. Option names below begin with `write-aid-`.

| Settings | Defaults |
|---|---|
| `characters-per-page`, `characters-per-sheet`, `decimal-places`, `reading-speed` | 1,800; 40,000; 2; 250 words/minute |
| `mode-line-visible`, `mode-line-scope`, `statistics-refresh-delay` | On; buffer; 1 second of idle time for the manuscript indicator |
| `enable-keybindings` | Off |
| `chapter-patterns` | Whole-line English/Russian patterns; replace or extend them with your own Emacs regular expressions |
| `frequency-min-length`, `frequency-min-occurrences`, `frequency-limit` | 1; 1; 100 (0 for unlimited) |
| `frequency-exclude-stopwords`, `english-stopwords`, `russian-stopwords` | Off; built-in editable word lists |
| `repetition-window`, `repetition-threshold`, `repetition-min-length`, `repetition-exclude-stopwords` | 120; 3; 4; on |
| `session-inactivity-threshold`, `session-checkpoint-interval` | 300 and 60 seconds |
| `data-directory` | `write-aid/` under `user-emacs-directory` (usually `~/.emacs.d/write-aid/`) |

## Storage and limits

`manuscripts.json`, `sessions.json`, and `snapshots.json` contain the definitions, goals, metrics, and checkpoints. They are local, validated, and replaced atomically. Use a separate data directory for each concurrently running Emacs process that writes WRITE-AID metadata; the package does not coordinate writes across processes. If it reports malformed metadata, keep a backup of the affected JSON before restoring a valid copy or moving the malformed file aside. Do not remove any manuscript text to repair metadata.

Version 0.1 supports local regular text files, not TRAMP paths or binary formats. Chapter detection, dialogue, and word segmentation are rules rather than language-specific parsers. For example, scripts written without spaces are not dictionary-segmented. Re-run or refresh a view after editing if a navigation link no longer points to the right text. There is no AI, grammar checking, document export, or cloud sync.

## Test

From the package directory:

```sh
emacs -Q --batch -L . -L test -l write-aid-test -f ert-run-tests-batch-and-exit
```

The ERT suite uses temporary source and metadata directories, including for the clean-restart test. See the [technical specification](SPECIFICATION.md) and [changelog](CHANGELOG.md) for the v0.1 scope.
