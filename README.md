# earwig-contrib

[![License: GPL v3](https://img.shields.io/badge/License-GPL_v3-blue.svg)](https://www.gnu.org/licenses/gpl-3.0)

Voice commands for [Earwig](https://github.com/thndrbrrr/earwig), contributed by its users. Each file in `commands/` is a group of commands that belong together, written as [phony.el](https://github.com/ErikPrantare/phony.el) rules, as described in Earwig's manual under "Commands of your own". Load only the files you want.

## Using them

Put `commands/` on your `load-path`, and load the files you want once Earwig is loaded:

```elisp
(add-to-list 'load-path "~/src/earwig-contrib/commands")

(with-eval-after-load 'earwig
  (require 'ewc-timers)
  (require 'ewc-org-capture)
  (require 'ewc-web))
```

Each file's Commentary lists its commands and settings (`M-x customize-group RET ewc-…`). Everything is prefixed `ewc-` (Earwig contrib); the command rules are `ewc-say-…`, so "what can I say" lists them under your commands. When two rules match the same words, yours and these win over Earwig's own; a few files take over an Earwig command on purpose, as noted below.

## Files

Earwig itself runs on macOS and Linux. In the table below, ✓ means the file doesn't depend on the operating system, ✗ means it needs macOS-only programs, and ⚙ means it works there once you set the setting named in the notes. Nothing has been tested on Windows, where Earwig doesn't run yet.

| File | What it does | macOS | Linux | Windows | Needs |
|------|--------------|:-----:|:-----:|:-------:|-------|
| `ewc-cleanup.el` | "clean up last paragraph" (or any part, or the selection) rewrites dictated text with an LLM in the background, then puts the result in its place; "cancel clean up" | ✓ | ✓ | ✓ | [Claude Code](https://claude.com/claude-code) (`claude`) by default, or any program set in `ewc-cleanup-command` that reads stdin and writes stdout  |
| `ewc-timers.el` | Kitchen timers ("timer 3 minutes"), alarms ("alarm half past five"), reminders ("remind me in 20 minutes to call Sam"); stop, cancel by name, list | ✓ | ⚙ | ⚙ | macOS: afplay, osascript and say. Elsewhere set `ewc-timer-play-command`, the two sound files and `ewc-reminder-notify-function` |
| `ewc-org-capture.el` | GTD inbox: "inbox call the dentist due Friday tagged phone", "remind me tomorrow to …", then "tag it", "schedule it", "due", "urgent", "refile it"; "file it", "discard it", "undo capture"; "open agenda", "toggle agenda". Takes over Earwig's "schedule" and "open agenda" | ✓ | ✓ | ✓ | Org; a capture template, `ewc-org-inbox-template` |
| `ewc-macos-capture.el` | "save this page" (Chrome's front tab as a link), "clip that" (the selection in any app, or the clipboard), "screenshot" / "full screenshot", each to the inbox | ✓ | ✗ | ✗ | osascript, pbpaste, screencapture, Google Chrome; Accessibility and Screen Recording permissions for Emacs; `ewc-org-capture.el`, `ewc-macos.el` |
| `ewc-macos.el` | "scroll down/up" in the app in front (takes over Earwig's "scroll"), "lock screen", "finder"; helpers for the other macOS files | ✓ | ✗ | ✗ | osascript, lsappinfo, pgrep, open; Accessibility permission for Emacs |
| `ewc-spotify.el` | "spotify", "next", "previous", "play", "pause" | ✓ | ✗ | ✗ | Spotify's AppleScript; `ewc-macos.el` |
| `ewc-web.el` | "google QUERY", "mail" (Gmail), "calendar" (Google Calendar), "Claude web" (claude.ai) | ✓ | ✓ | ✓ | A browser, through `browse-url` |
| `ewc-denote.el` | "new note about TITLE", "find note NAME" | ✓ | ✓ | ✓ | denote, consult, consult-denote; a `find` program for "find note NAME" |
| `ewc-emacs.el` | "toggle margins", "new buffer", "messages", "eval [buffer \| region]", "git" (Magit's status) | ✓ | ✓ | ✓ | olivetti for margins, Magit for "git" |

## Contributing

Fork and clone the [repository](https://github.com/thndrbrrr/earwig-contrib), add your commands on a branch, and open a pull request.

Add a file to `commands/` for a group of commands, named `ewc-GROUP.el`, with:

- a Commentary that lists its commands as they're said, its settings, and what it needs, including any operating system;
- `(require 'earwig)` and `(require 'phony)`, and a `provide` of its name;
- `ewc-` names, with `ewc-say-…` for the command rules and `ewc--…` for rules that only go into other rules;
- a row in the table above.

## License

Distributed under the terms of the GNU General Public License Version 3. See `LICENSE` for details.
