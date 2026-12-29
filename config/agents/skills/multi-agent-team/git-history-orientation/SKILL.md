---
name: git-history-orientation
description: Map frequently changed files, contributors, and cadence from local Git history to decide where to read first.
---

# Git history orientation

Run from the requested subtree. Use local history only. Check for a shallow
clone and uncommitted changes before interpreting gaps.

```sh
git rev-parse --is-shallow-repository
git status --short -- .
git log --no-merges --since="1 year ago" --format= --name-only HEAD -- . | sed '/^$/d' | sort | uniq -c | sort -nr | head -20
git shortlog -sn --no-merges HEAD -- .
git shortlog -sn --no-merges --since="6 months ago" HEAD -- .
git log --no-merges --format=%as HEAD -- . | cut -c1-7 | sort | uniq -c
```

Adjust the windows to the question. Exclude generated or vendored noise.
Compare recent contributors with longer history and check for squash or
merge bias before inferring ownership. Report the scope, limits, and which
files to inspect first. Commit counts alone cannot establish productivity,
quality, or a root cause.
