# AGENTS.md

`gog.el` is an Emacs Lisp package that reads, organizes and drafts Gmail messages and Google Calendar events of several Google accounts through the `gog` CLI (https://github.com/openclaw/gogcli, v0.48 or later). It is actively maintained until its successor, `gwscli.el` (https://github.com/conao3/gwscli.el), is complete.

## Layout

- `gog.el`: running `gog` (`gog-run`, `gog-run-read`, `gog-run-all`), FIFO concurrency bounding (`gog-process-max`), timeouts (`gog-process-timeout`), account discovery, alias/label/calendar cache reset (`gog-clear-caches`), error parsing, URL validation, and public `autoload` declarations.
- `gog-mail.el`: requires the four files below, so `(require 'gog-mail)` loads every mail feature.
- `gog-mail-core.el`: `gog-mail-thread` structs, labels, list helpers shared with the dashboard, and thread mutations. It requires only `gog` among the files of this package.
- `gog-mail-search.el`: the search buffer (`gog-mail-search-mode`).
- `gog-mail-show.el`: the thread buffer (`gog-mail-show-mode`, `gog-mail-message` structs), MIME rendering, and on-demand body loading (`gog-mail--load-body`).
- `gog-mail-draft.el`: the draft buffer (`gog-mail-draft-mode` on `message-mode`).
- `gog-calendar.el`: the calendar buffer (`gog-calendar-mode`), event details (`*gog-event*`), IANA timezone preservation (`gog-calendar-timezone`), unification of event copies (`gog-calendar--unify-copies`), and event mutations with series scopes (`gog-calendar--scope-target`).
- `gog-dashboard.el`: the dashboard (`gog-dashboard-mode`), combining matching mail threads and upcoming events with live cross-buffer synchronization.
- `test/gog-tests.el`: deterministic `cort` regression and CLI contract tests (`gog/cli-help-contract`). The test file does not provide a feature, as MELPA requires.
- `test/fake-gog`: a stand-in for `gog` that returns canned JSON from `test/fixtures`, simulates error/concurrency conditions, and records arguments under `GOG_FAKE_DIR`. Fixtures follow `gog` v0.48+ JSON output and hold only placeholder data (`you@example.com`, `example.org`).
- `Keg`, `Makefile`, `flake.nix`, `.github/workflows/ci.yml`: build, `keg lint`, `cort` tests, `elsmith` minimum-Emacs (`31.1`) `version-check`, and Nix flake verification.

## Verification

Run all static, unit, and contract checks inside the Nix development shell:

```sh
nix develop --command make check
nix build --no-link
nix flake check
nix fmt -- --ci
```

`make check` runs `keg lint`, deterministic `cort` tests (without fixed sleep delays), `gog --help` subcommand/flag contract checks against `gogcli`, and `elsmith` `version-check`.

For GUI verification, launch Emacs on an isolated headless desktop (such as `sellaite`) with placeholder data (`GOG_GUI_DEMO=1` or `test/fake-gog`) first so personal data never enters screenshots, and verify real-account behavior last using self-addressed test threads and immediately deleted drafts/events (never invoke `calendar respond` on real organizer invites).

## Feature Map and View State Transitions

| Screen | Entry point | Key actions | States |
| :--- | :--- | :--- | :--- |
| Search (`*gog-mail: QUERY*`) | `M-x gog-mail`, `gog-mail-bookmark-jump` | `RET` open, `n`/`p` move (stops before footer), `a` archive, `d` trash, `u` unread, `*` star, `+`/`-` labels, `>` next page, `s` search again in this buffer (`C-u s` in another), `S` $O(N \log N)$ sort, `g`/`C-u g` reload | `loading` (`:searching`), `empty` (`No threads match QUERY.`), `success`, `partial error` (per-account error footer), `error` (`:error`), `cancelled` |
| Thread (`*gog-thread: ...*`) | `RET` in list, `gog-mail-show-bookmark-jump` | `TAB` fold (reads a folded body on first open), `M-n`/`M-p` sibling thread (skips archived/trashed, syncs parent point), `H` HTML toggle, `i` load remote images, `w` save attachment, `r`/`R`/`f` draft, `g`/`C-u g` reload | `loading` (`:loading`), `success`, `folded` (`gog-mail-message-pending` until the body is read), `partial error` (per-message raw decode failure, repeated on the next open, or read-only `UNREAD` removal failure isolated), `error`, `cancelled` |
| Draft (`*gog-draft: ...*`) | `M-x gog-mail-compose`, `r`, `R`, `f`, `c` | `C-c C-c`/`C-c C-s`/`C-c C-d` save and close, `C-x C-s` save and continue, `C-c C-k` discard; a forward has a read-only `Subject:` and only `C-c C-c` | `clean`, `modified` (kill-buffer / kill-emacs prompt), `saving` (`gog-mail--saving-draft` blocks concurrent save and prompts on kill), `saved` (`:draft-id` assigned) |
| Calendar (`*gog-calendar*`) & Event (`*gog-event*`) | `M-x gog-calendar`, `gog-calendar-bookmark-jump` | `n`/`p` move, `f`/`b` shift by `gog-calendar-days`, `.` today, `j` date, `RET` details (`Link` button), `c` create, `e` partial update, `d` delete (both ask for the series scope and attendee notification), `R` respond, `g`/`C-u g` reload | `loading` (`:loading`), `empty` (`No events`), `success`, `partial error`, `error` (`:error`), `cancelled` |
| Dashboard (`*gog-dashboard*`) | `M-x gog-dashboard`, `gog-dashboard-bookmark-jump` | Thread actions on mail lines, `RET`/`c`/`e`/`d`/`R`/`o`/`W` on event lines, `m` mail search, `C` calendar, `g`/`C-u g` reload | `loading` (`:loading`), `empty` (`No threads match QUERY.` / `No events`), `success`, `partial error`, `error` (`:error`), `cancelled` |

## Conventions

- `require` forms between the files of this package never form a cycle (`gog/require-graph`), so every feature loads on its own. A file that binds a command of a file it does not require declares it with `autoload`.
- Prefix public symbols with `gog-` and private symbols with `gog--` (`gog-mail--`, `gog-calendar--`, `gog-dashboard--`). Keep docstring first lines within 74 characters in imperative mood.
- Every CLI call passes `--gmail-no-send --json --no-input` via `gog--arguments`. `gog--process` enforces `gog-process-max` with a FIFO queue; timeouts start only when a process actually spawns.
- Exit code `3` means empty results ONLY for read-only commands routed through `gog-run-read` / `gog-run-all` (`auth list`, `auth alias list`, `gmail search`, `gmail labels list`, `gmail thread get`, `gmail url`, `calendar calendars`, `calendar events`). `calendar event`, which reads the series before a change, and mutating commands use `gog-run`, which treats exit code `3` as a `gog-error` so UI state never advances on a failed write.
- View loads bind `gog--load` via `gog--begin-load`; killing a buffer, changing major mode, or starting a newer reload cancels both running processes and queued jobs (`vow-buffer-killed`) and discards stale completions via `gog--current-load-p`.
- `gog-mail-thread-change-functions` synchronizes thread labels and archived/trashed state across search, thread, and dashboard buffers; `gog-calendar-event-change-functions` reloads all live calendar and dashboard buffers after event mutations.
- `gog-calendar--require-calendar` guards every event mutation: it refuses calendars whose cached `accessRole` is `reader` or `freeBusyReader`, and lets unknown roles through to `gog`.
- `gog calendar update` and `delete` take `--scope all` with the ID of the series (`recurringEventId`), and `single` or `future` with `--original-start` copied unchanged from the event JSON. `--from` and `--to` for `all` are the times of the first event of the series.
- Thread and draft buffers open with `pop-to-buffer`; moving to a sibling thread stays in the same window.
- Bookmark handler names and record keys, `defcustom` names, and the argument of `gog-mail-thread-change-functions` are backward-compatible contracts (`gog/compatibility`). The version in `gog.el` and `flake.nix` is the same.
- When a workflow or `uses:` reference changes, update `.github/workflows/actions.lock` together with the workflow.

## Security Boundaries

| Boundary | Mechanism | Regression tests |
| :--- | :--- | :--- |
| No mail sending | Every CLI invocation prepends `--gmail-no-send`; `gog-mail-draft-mode` binds `message-send-mail-function`, `send-mail-function`, and `message-send-hook` to `gog-mail--forbid-send` (`user-error`) and remaps send keys to `gog-mail-save-draft`. | `gog/arguments`, `gog-mail/draft-forbid-send` |
| Cleared recipients on draft update | `gog-mail-draft-arguments` always passes explicit `--to`, `--cc`, and `--bcc` (including empty strings) on `gmail drafts update` so removed recipients do not persist server-side. | `gog-mail/draft-arguments`, `gog-mail/draft-update-clears-cc-bcc` |
| Private temporary files | `gog-with-text-file` wraps temporary file creation in `(with-file-modes #o600 ...)` and deletes the file in `unwind-protect`. | `gog/temporary-file-on-error`, `gog/temp-file-modes-and-cancellable-wait` |
| Remote HTML tracking protection | HTML rendering binds `untrusted-content` to `t` and `shr-blocked-images` to `"."` until the user explicitly invokes `gog-mail-show-load-images` (`i`) in that thread. | `gog-mail/reply-and-remote-images` |
| External URL & text sanitization | `gog--validate-url` permits only `http://` and `https://` URLs before `browse-url`; `gog--one-line` strips Unicode BiDi overrides and C0/C1/DEL control characters from untrusted headers and filenames. | `gog/url-scheme-and-sanitization`, `gog/search-bounds-event-link-and-cjk-width` |
| Option-injection separation | `gmail search` places `--` before the user query so leading `-` terms (`-in:inbox`) are never parsed as CLI flags. | `gog-mail/search-arguments` |
