---
name: scratch-log
description: Keep a private, local decision log when explicitly asked for a scratch log or audit notes.
---

# Scratch log

From the worktree root, check `git check-ignore -q -- .codex/scratch-log.md`
(use `.claude/scratch-log.md` in Claude Code). Write there only if ignored
and writable. Otherwise, including outside Git, use
`/private/tmp/codex-scratch-logs/<repo-or-dir>-<date>.md`. Leave ignore
rules alone.

Record task, start time, worktree, and branch once. Append dated decisions,
assumptions, review fixes, and validation results with their evidence.
Append corrections when facts change. Omit secrets, private data, and raw
output.

Keep the log out of commits, patches, and PRs unless explicitly requested.
Report its path and any unresolved gaps.
