---
name: codex-config-maintenance
description: Maintain Diego's dotfiles-managed Codex and Claude settings, agent instructions, skills, hooks, and approval rules.
---

# Agent configuration

Work in the dotfiles checkout (normally `~/dotfiles`). Use the source map
under "Agent configuration" in `docs/dotfiles-reference.md`. Edit sources
only. Keep office endpoints, trust entries, rules, hooks, and skills
private. Never print decrypted state.

## Verify from the repo root

- Run `just check-agents` for settings, hooks, or rules. Check changed
  permissions with `codex execpolicy check --rules <file> -- <command>`
  using both expected and unintended matches. This doesn't run the command.
- For skills, parse the frontmatter and `agents/openai.yaml` with PyYAML
  or Ruby YAML. Check invocation policy, links, and a realistic example.
- For instructions or discovery, inspect only the relevant parts of
  `codex debug prompt-input smoke`. It reads the installed configuration.
- On office, check changed private state with `bin/files/dotfiles-local-state check`.
- Run `just check` last. Report which edits are linked and which still need
  activation. Never overwrite `~/.codex/config.toml`.
