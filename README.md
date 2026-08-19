# magit-review

[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](#license)
[![Emacs](https://img.shields.io/badge/Emacs-29.1%2B-7F5AB6?logo=gnu-emacs&logoColor=white)](https://www.gnu.org/software/emacs/)

magit-review adds a code review layer to Magit diff buffers. Leave typed
comments on lines, ranges, files, or the review as a whole; track which files
and hunks you have already looked at; and export the finished review as
Markdown structured for AI agents. It has the same goals as
[tuicr](https://tuicr.dev/), but the review lives directly inside real
`magit-diff` buffers, so staging, refreshing, and navigation keep working
unchanged.

## Table of contents

- [Features](#features)
- [Installation](#installation)
- [Getting started](#getting-started)
- [Usage](#usage)
  - [Key bindings](#key-bindings)
  - [Editing comments](#editing-comments)
  - [Sessions](#sessions)
  - [Reviewing uncommitted changes](#reviewing-uncommitted-changes)
  - [Exporting](#exporting)
- [Configuration](#configuration)
- [Caveats](#caveats)
- [Alternatives](#alternatives)
- [Development](#development)
- [Contributing](#contributing)
- [License](#license)

## Features

- Line, range, file, and review-level comments with configurable types
  (issue, suggestion, question, note, praise).
- Per-file and per-hunk viewed tracking, with staleness detection when the
  diff content changed.
- Persistent sessions keyed by repository and diff identity. A session
  survives new commits on the reviewed range, and reviews of uncommitted
  changes follow their changes into the commit automatically.
- Markdown export to the kill ring and clipboard, structured for AI agents
  (numbered comments with `path:line` anchors and a type legend).
- Comments render as overlays, so Magit staging, refreshing, and navigation
  keep working unchanged.

## Installation

magit-review is not yet on MELPA. It requires Emacs 29.1, Magit 4.4, and
Transient 0.7 or later.

Install directly from the repository with `package-vc-install`:

```elisp
(package-vc-install "https://github.com/ragone/magit-review")
```

Or with straight.el:

```elisp
(use-package magit-review
  :straight (:host github :repo "ragone/magit-review")
  :after magit)
```

Or with [Doom Emacs](https://github.com/doomemacs/doomemacs), in
`packages.el`:

```elisp
(package! magit-review
  :recipe (:host github :repo "ragone/magit-review"))
```

and in `config.el`:

```elisp
(after! magit
  (require 'magit-review))
```

then run `doom sync` and restart Emacs.

## Getting started

Open any Magit diff, revision, or status buffer and press `'` to open the
review transient. Press `a` to add a comment at point — the first comment
starts a session, and the session resumes automatically the next time you
open the same diff. When you are done, press `x` to copy the review as
Markdown.

## Usage

### Key bindings

The review transient is bound to `'` in Magit diff, revision, and status
buffers, and `magit-review-dispatch` is also on `'` in the `magit-dispatch`
transient.

| Key       | Action                                                          |
|-----------|-----------------------------------------------------------------|
| `a`       | Add a comment (dwim: region, line, file heading, or summary)    |
| `f`       | Add a file-level comment                                        |
| `r`       | Edit the review summary                                         |
| `e`       | Edit the comment at point                                       |
| `t`       | Set the type of the comment at point                            |
| `k`       | Delete the comment at point                                     |
| `v` / `V` | Toggle file / hunk viewed                                       |
| `n` / `p` | Next / previous comment                                         |
| `l`       | List all comments (`RET` jumps to a comment)                    |
| `x` / `X` | Export markdown to kill ring / to a buffer                      |
| `s`       | List all stored sessions                                        |
| `D`       | Delete the current session                                      |

### Editing comments

Comments use a pop-up edit buffer: `C-c C-c` saves, `C-c C-k` cancels, and
`C-c C-t` sets the comment type.

### Sessions

Sessions are stored as JSON files keyed by repository and diff identity, so a
review survives restarting Emacs and new commits on the reviewed range. When
you commit reviewed uncommitted changes, the review follows automatically: on
the next refresh, comments whose change landed in `HEAD` move to that
commit's session, and comments whose change no longer exists anywhere are
discarded. When everything moved, the summary moves too and the empty
worktree session is deleted — open the commit (`RET` on it, or `' s`) to
continue the review there.

Comments anchor to (file, side, line) in old/new file coordinates, plus the
hunk header and the raw diff lines as context. When the diff changes, a
comment whose line still resolves but whose text changed renders with a
"(moved)" tag. A comment whose position left the diff becomes orphaned: it
stays in the session, appears in the comment list and in exports, and is
flagged as outdated.

### Reviewing uncommitted changes

Reviews also work on uncommitted changes. The status buffer's staged and
unstaged sections, `magit diff --cached`, and `magit diff` all share one
worktree session per repository, so a comment made in the status buffer
appears in the standalone diff buffers and the other way around. When a file
has both staged and unstaged changes, a comment attaches to the section whose
content matches its anchor.

### Exporting

`x` copies the review to the kill ring and clipboard as Markdown; `X` renders
it into a buffer instead. The export numbers each comment, anchors it as
`path:line`, and includes a legend explaining the comment types, so the
output can be pasted directly into a PR description or handed to an AI agent.

## Configuration

| Variable                              | Default                       | Description                                                        |
|---------------------------------------|-------------------------------|--------------------------------------------------------------------|
| `magit-review-store-directory`        | `magit-review/` in `user-emacs-directory` | Where session JSON files live                          |
| `magit-review-comment-types`          | issue, suggestion, question, note, praise | The list of `(ID LABEL DEFINITION FACE)` comment types |
| `magit-review-auto-resume`            | `t`                           | Resume existing sessions automatically                              |
| `magit-review-export-include-legend`  | `t`                           | Include the type legend in exports                                  |
| `magit-review-dispatch-key`           | `'`                           | The key for the review transient in diff buffers                    |
| `magit-review-down-commands`          | `next-line`, evil variants    | Down-motion commands taught to cross comment overlays               |

## Caveats

The `'` binding shadows other packages in diff, revision, and status buffers.
Without evil, `'` belongs to `forge-dispatch`, which keeps its `N` binding
there. With evil-collection, `'` belongs to `magit-submodule`, which stays
reachable on `o` in the `magit-dispatch` transient. Customize
`magit-review-dispatch-key` to change or remove the binding.

## Alternatives

- [tuicr](https://tuicr.dev/) — the same review workflow as a standalone
  terminal UI, outside Emacs.
- [Forge](https://github.com/magit/forge) — reviewing pull requests on a
  forge such as GitHub or GitLab. magit-review is local-first and
  forge-agnostic; Forge/GitHub PR submission is out of scope for v1, but the
  seams exist: comments carry a `lifecycle` field, sessions store the exact
  range OIDs, and `magit-review-export--collect` is the single boundary a
  future submission module consumes.

## Development

```sh
make test     # run the ERT suite (unit + integration against a scripted git repo)
make compile  # byte-compile with warnings as errors
```

The package is split into `magit-review-core.el` (data model and store),
`magit-review-anchor.el` (anchoring comments in diff buffers),
`magit-review-render.el` (rendering review data as overlays), and
`magit-review-export.el` (Markdown export).

## Contributing

Bug reports and pull requests are welcome on the
[issue tracker](https://github.com/ragone/magit-review/issues). Please
include the Emacs and Magit versions, and for rendering issues a recipe
starting from `emacs -Q`.

## License

Distributed under the [MIT license](https://opensource.org/licenses/MIT).
