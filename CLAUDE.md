# CLAUDE.md

Instructions for Claude Code when working in this repository. See `README.org` for full project documentation.

## Project Overview

Orgist is an Emacs Lisp package for bidirectional sync between Todoist and Org-Mode. Read path is complete; write-back runs in dry-run mode.

## Commands

```bash
# Offline replay tests (primary — no API token needed)
./test-run.sh                     # All projects, then ERT suites
./test-run.sh Orgtest             # One project
./test-run.sh ert                 # Standalone ERT regression suites only
./test-run.sh sole-writer         # Background syncs with orgist-sole-writer, incl. an edit during a sync
./test-run.sh rebuild             # Snapshots rebuilt from Todoist, with planted drift both ways

# Record fresh API responses (needs TODOIST_API_TOKEN or `pass`)
./test-run.sh record Orgtest

# Live API tests (needs TODOIST_API_TOKEN or `pass`), in a throwaway base dir
./test-run.sh live                # Pull all projects
./test-run.sh live Orgtest        # Pull one project
./test-run.sh live-writeback      # Write-back round trips on Orgtest (also needs pandoc)
```

Never run orgist batch code against the real `orgist-base-dir`: in batch, write-back executes without the review buffer for every file there.  Any run on real data, or a copy of it, sets `orgist-read-only`, which refuses every remote write by operation.

## Dependencies

- `request` (Emacs HTTP library)
- `org-sync-confirm` (review buffer; `~/.emacs.d/elpaca/sources/org-sync-confirm`)
- `org` (Org-Mode)
- `pandoc` (optional, for markdown → org conversion)
