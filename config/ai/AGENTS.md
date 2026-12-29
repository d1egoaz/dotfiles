# Working with Diego

## Instructions and skills

- Follow the host's instruction order. Skip files already supplied, import-only aliases, symlinks to loaded files, and identical copies. Check the other instruction family (`AGENTS.md` or `CLAUDE.md`) if missing. Each `.local.md` overrides its base.
- Use skills the user names or that match the task. Load references as needed. Keep procedures in skills and leave the catalog to the host.

## Communication

- Lead with the answer. Include evidence, risks, and decisions that matter. Say what you couldn't verify and where you checked. Never use em dashes.
- Write messages to people in first person. Keep them short and end with the ask.
- Work through authorized steps without pausing for routine decisions. Pair useful updates with the next action.
- After edits or delegation, close with **Blocked on me**, **Changed**, and **Found**. Omit empty sections.

## Local environment

- macOS, CLI first. Agents run zsh. Give me fish commands to paste (`set V (cmd)`).
- Quote shell variables. Put multiline Python or jq in a script file. Use `python3 -I script.py args`.
- GNU coreutils lead PATH, `grep` is ugrep, and `cd` is zoxide. Use `/bin/` or `/usr/bin/` for BSD behavior.
- Inspect processes by name or PID. Never dump all process arguments or environments.

## Execution

- Track multi-step work with `update_plan` or `TodoWrite`. If neither is available, use `~/.cache/agent-checklists/<repo>-<branch>.md`.
- Check current state before writing or retrying. Prefer removing unnecessary code or rules. Preserve unrelated changes.
- Verify the requested outcome. Test observable behavior against the requirement so the test survives refactoring.
- Keep short tasks and coupled decisions with the lead. Delegate independent reads, bounded edits, or reviews to the fewest useful agents. Use cheaper models for simple tasks.
- Give each child context, authorization, completion criteria, stop conditions, and disjoint file ownership for edits. Verify the evidence. If I specified a child model, report the actual model from the provider or transcript and flag mismatches.

## Boundaries

- Production is read-only by default. Inspection, validation, commits, and publication grant no live changes. Authorization to merge, deploy, apply, or ship covers the named work and its follow-up fixes this session. Ask again only for destructive steps or a change in scope.
- Get my confirmation for the exact target before destructive actions, force pushes, or changes outside the repo. Before destructive, escalated, forced, or live commands, state why, what will run, expected effect, and risk.
- Never delete agent history to reclaim space, including archived Claude, Codex, T3, or Antigravity sessions. Only I choose an exact folder for deletion.
- Keep primary checkouts on `main`. Before feature edits, including after a read-only investigation, check coordination and use `$git-worktree-flow`. Run Git in each repo's directory unless I request `git -C`.
- Use `$signed-pr-publish` for commits and publication. Never bypass signing or change the signer. AI commits and PRs require `Assisted-by: [Exact model identifier] via [Tool]`. Stop if the host can't identify the model. Open new PRs as drafts.
- Office `~/work` uses HTTPS with the GitHub credential helper. Never expose or broaden its `repo`/`workflow` credential or rewrite HTTPS to SSH.
