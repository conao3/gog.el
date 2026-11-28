# AGENTS.md

`gog.el` is an Emacs Lisp package that reads, organizes and drafts Gmail messages and Google Calendar events of several Google accounts through the gog CLI (https://github.com/openclaw/gogcli).

## Layout

- `gog.el`: running gog (`gog-run`, `gog-run-all`), the account list, aliases and error messages.
- `gog-mail.el`: the search buffer (`gog-mail-search-mode`), the thread buffer (`gog-mail-show-mode`), the thread actions and the draft buffer (`gog-mail-draft-mode` on `message-mode`).
- `gog-calendar.el`: the calendar buffer (`gog-calendar-mode`) and the event actions.
- `gog-dashboard.el`: the dashboard (`gog-dashboard-mode`), which reuses the thread and event lines and actions.
- `test/gog-tests.el`: tests written with cort. The test file does not provide a feature, as MELPA requires.
- `test/fake-gog`: a stand-in for gog that returns the JSON in `test/fixtures` and records its arguments under `GOG_FAKE_DIR`. Fixtures follow the shape of gog v0.48.1 output and hold only placeholder data (`you@example.com`, `example.org`).
- `Keg`: package recipe and development dependencies for keg.
- `Makefile`: the deps (vow from GitHub), build, lint, test, and check targets.
- `flake.nix`: the development shell (Emacs, GNU Make, keg), `nix run` (Emacs with the package and vow loaded), and `nix fmt`.
- `.github/workflows/ci.yml`: runs `make check` on every Emacs version in the matrix.

## Verification

Run the checks inside the development shell:

```sh
nix develop --command make check
```

`make check` runs `keg lint` and the cort tests. CI runs the same target. Changes to what the buffers show are also checked in a GUI Emacs against real accounts authorized in gog.

## Conventions

- Prefix every symbol with `gog-`; private symbols use `gog--` (`gog-mail--`, `gog-calendar--`, `gog-dashboard--` in the other files).
- A thread line carries the `gog-mail-thread` text property and an event line the `gog-calendar-event` property, so the actions work in every buffer that shows them. After a thread changes, `gog-mail-thread-change-functions` lets other buffers redraw; after an event changes, the buffer is reread with its `revert-buffer-function`.
- Every request runs gog with `--json --no-input` through `gog-run`. Parse stdout as JSON; on failure, gog writes the JSON error to stdout and a text message to stderr, and `gog-run` takes the first stderr line as the message and the exit code from the process.
- Asynchronous calls use vow. Commands start the work and return; results are drawn when the vow settles, and failures go to `gog-report`.
- Put a Gmail query after `--`, so a query that starts with `-` is not read as an option. Pass message bodies through a private temporary file (`gog-with-text-file`).
- The package does not send mail. Replies and new messages are saved as Gmail drafts.
- Keep the lower bound of `Package-Requires` in the CI matrix. The lower bound is the latest stable Emacs release at the time the package is created.
- When a workflow or a `uses:` line changes, run `gh actions-lock` and commit `.github/workflows/actions.lock` together with the workflow.
