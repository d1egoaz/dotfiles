---
name: git-worktree-flow
description: Prepare, reuse, or repair an isolated Git worktree for feature or PR edits when the repository uses worktrees.
---

# Git worktrees

1. Check repo instructions, `git status -sb`, and `git worktree list --porcelain`.
   Reuse the intended checkout, including one the host already prepared.
   Leave unrelated changes alone.
2. For a new worktree, honor the requested base. Otherwise fetch `origin/main`
   using the repo's authentication setup. Choose an unused, single directory
   name under `~/.codex/worktrees/`. Check for existing branches and symlinks.
3. Run `git worktree add --no-track -b <branch> <path> <base>` so the new
   branch doesn't track the base. Enter it and verify the path, branch, and
   starting commit before editing.
4. If setup needs an ignored local file such as `.env`, confirm the target is
   absent and ignored with `git check-ignore -q -- <path>`. Symlink from the
   primary checkout and recheck. Never read or print its contents.

Inspect before repair. Get authorization before resetting, removing a
worktree, or deleting a branch. Publication is a separate step.
