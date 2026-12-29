---
name: signed-pr-publish
description: Sign and attribute Git commits, push branches, and publish or update pull requests. Skip read-only PR queries.
---

# Signed publication

Carry out the steps already authorized for this work. A commit alone
grants no push, PR, merge, or deployment. Follow the repo's branch and
publication rules.

## Commit

1. Check the staged and unstaged diffs. For "commit staged files", use the
   index as it stands. Otherwise commit only the requested changes and
   leave unrelated staged work in the index.
2. Use a Conventional Commit and end the message with
   `Assisted-by: [Exact model identifier] via [Tool]`. Substitute the
   host-reported model and tool. Stop if unknown. Preserve existing trailers.
3. Run `git commit -S` with the configured signer. Verify the signature,
   actual files and exact trailer before pushing. See [commands and signing
   failures](references/commands.md).

## Publish

- Refresh the base and confirm the intended remote, branch, and head. Use
  `git push -u origin <branch>` for a new feature branch. Verify the remote SHA.
- Open new PRs as drafts. Summarize the problem, change, validation, risks,
  and remaining work. Include the same attribution format in the body.
- Read back the head, files, body, draft state, and checks. Mark ready only
  when authorized to do so or to merge. For an authorized merge, respect
  required reviews and checks, then verify the merged result.
