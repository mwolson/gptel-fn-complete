# Agent Instructions

## Project overview

gptel-fn-complete is an Emacs Lisp package that rewrites the function at point
through gptel.

## Conventions

- Keep the package as a single-file Emacs Lisp library unless there is a clear
  reason to split it.
- Keep user-facing README examples in sync with command behavior.
- Prefer small, local Emacs batch checks for syntax and behavior changes.

## Checks

For syntax sanity after editing the package file, run:

```sh
emacs -Q --batch --eval '(progn (with-temp-buffer (insert-file-contents "gptel-fn-complete.el") (check-parens)))'
```

The GitHub workflow (`.github/workflows/ci.yml`) runs strict byte-compilation,
native Melpazoid checks (without Docker), and a `melpa/package-build` install
check across Emacs 29.1 and 31.1.

## PR screenshots

User-facing Emacs changes count as UI changes and should include screenshots in
the PR description (uploaded via `gh-pr-screenshot` and inlined under
`## Screenshots`), covering affected states such as `*Warnings*` buffers,
interactive diffs/completions, or `M-x customize-option` buffers. On
Cairo-enabled GUI Emacs, capture crisp PNGs under `tmp/` (untracked) using
`(x-export-frames (selected-frame) 'png)` after `(message nil)` and
`(redisplay t)`.

## Releasing

Before release, fetch tags and review commits since the previous tag. Update the
`Version:` header in `gptel-fn-complete.el` and commit that bump separately with
message `chore: bump version to <version>`.

For GitHub release notes, start with a short summary, group related changes
under descriptive headings, and avoid a single generic `## Changes` section when
the release has multiple themes. Put user-visible behavior first and internal
maintenance later. Keep the "Full Changelog" link at the bottom when GitHub
generated one. Do not include routine verification sections or lists of check
commands in public release notes; report validation in the chat handoff instead.
