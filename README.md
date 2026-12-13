# git-utils
Small helpers for using git

## `git-group-commits`

On the branch you want to update, pass the commit immediately before the group
and an unused local branch name for the grouped commits:

```sh
./git-group-commits HEAD~3 fixes
```

Git merges the temporary branch at the old tip into the base commit using
`git merge --no-ff --no-edit`. On `main`, Git generates
`Merge branch 'fixes' into main`. You can edit the message afterward with
`git commit --amend --only`.

The current branch advances by fast-forward, preserving the original commit
hashes and any staged or unstaged changes. The temporary branch and worktree
are removed. Use `git log --first-parent` to see the group as one entry.

## `sub-rebase`

Rebase gradually: replay branch commits over newer commits on target branch, to handle the conflicts in smaller units.

See post: [Break big merges to smaller pieces](https://yairchu.github.io/posts/split-merge-to-smaller-pieces)

## `sub-merge.sh`

A merging variant of `sub-rebase.sh`

## `git-w.py`

A tool to normalize line endings to reduce diffs.
It may normalize line endings to either '\n' (unix) or '\r\n' (windows)
depending on which one best reduces the diff size.

## `submodules-dedup.py`

A tool to avoid recloning submodules that are repeated across different repositories.
