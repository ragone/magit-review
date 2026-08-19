# magit-review

A code review layer for Magit diff buffers. Same goals as [tuicr](https://tuicr.dev/), but the review lives directly inside real `magit-diff` buffers.

## Features

- Line, range, file, and review-level comments with configurable types (issue, suggestion, question, note, praise).
- Per-file and per-hunk viewed tracking, with staleness detection when the diff content changed.
- Persistent sessions keyed by repository and diff identity. A session survives new commits on the reviewed range.
- Markdown export to the kill ring and clipboard, structured for AI agents (numbered comments with `path:line` anchors and a type legend).
- Comments render as overlays, so Magit staging, refreshing, and navigation keep working unchanged.

## Usage

Press `'` in any Magit diff, revision, or status buffer to open the review transient:

| Key | Action |
|-----|--------|
| `a` | Add a comment (dwim: region, line, file heading, or summary) |
| `f` | Add a file-level comment |
| `r` | Edit the review summary |
| `e` | Edit the comment at point |
| `t` | Set the type of the comment at point |
| `k` | Delete the comment at point |
| `v` / `V` | Toggle file / hunk viewed |
| `n` / `p` | Next / previous comment |
| `l` | List all comments (`RET` jumps to a comment) |
| `x` / `X` | Export markdown to kill ring / to a buffer |
| `m` | Migrate the session to a commit (default `HEAD`) |
| `s` | List all stored sessions |
| `D` | Delete the current session |

The first comment starts a session. Sessions resume automatically when you open the same diff again. Comments use a pop-up edit buffer: `C-c C-c` saves, `C-c C-k` cancels, `C-c C-t` sets the type.

`magit-review-dispatch` is also on `'` in the `magit-dispatch` transient.

When you commit reviewed uncommitted changes, the review follows automatically: on the next refresh, comments whose change landed in `HEAD` move to that commit's session, and comments whose change no longer exists anywhere are discarded. When everything moved, the summary moves too and the empty worktree session is deleted - open the commit (`RET` on it, or `' s`) to continue the review there. `' m` (migrate) stays available to move a session onto a different commit manually.

Reviews also work on uncommitted changes. The status buffer's staged and unstaged sections, `magit diff --cached`, and `magit diff` all share one worktree session per repository, so a comment made in the status buffer appears in the standalone diff buffers and the other way around. When a file has both staged and unstaged changes, a comment attaches to the section whose content matches its anchor.

Note: the `'` binding shadows other packages in diff, revision, and status buffers. Without evil, `'` belongs to `forge-dispatch`, which keeps its `N` binding there. With evil-collection, `'` belongs to `magit-submodule`, which stays reachable on `o` in the `magit-dispatch` transient. Customize `magit-review-dispatch-key` to change or remove the binding.

## Installation

With straight.el:

```elisp
(use-package magit-review
  :straight (:local-repo "~/Developer/lisp/magit-review")
  :after magit)
```

## Configuration

- `magit-review-store-directory` - where session JSON files live. Default: `magit-review/` in your Emacs directory.
- `magit-review-comment-types` - the list of `(ID LABEL DEFINITION FACE)` comment types.
- `magit-review-auto-resume` - resume existing sessions automatically. Default: `t`.
- `magit-review-export-include-legend` - include the type legend in exports. Default: `t`.
- `magit-review-dispatch-key` - the key for the review transient in diff buffers. Default: `'`.

## Development

```sh
make test     # run the ERT suite (unit + integration against a scripted git repo)
make compile  # byte-compile with warnings as errors
```

Comments anchor to (file, side, line) in old/new file coordinates, plus the hunk header and the raw diff lines as context. When the diff changes, a comment whose line still resolves but whose text changed renders with a "(moved)" tag. A comment whose position left the diff becomes orphaned: it stays in the session, appears in the comment list and in exports, and is flagged as outdated.

Forge/GitHub PR submission is out of scope for v1. The seams exist: comments carry a `lifecycle` field, sessions store the exact range OIDs, and `magit-review-export--collect` is the single boundary a future submission module consumes.
