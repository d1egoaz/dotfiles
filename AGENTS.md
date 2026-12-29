# Dotfiles

- Work directly on `main` in the primary checkout. This overrides the global worktree and PR defaults. Use a linked worktree only on request. Stage exact files. When publishing, use `git push origin main`.
- Run `just` from the repo root. See `just --list` for recipes. `just check` formats Nix first. Protect unrelated edits and verify them afterward. Never use `--impure`.
- Edit sources. Direct links into `config/` reflect edits immediately. Generated files require an authorized `just switch`. Report any sudo or interactive blocker instead of replacing generated files by hand.

## Agent setup

Use `$codex-config-maintenance` for instructions, skills, models, hooks, rules, and config. Run its targeted checks before `just check`. Keep office-only settings and skills out of shared files. On office machines, `just switch` restores missing local state. Run `just local-state-sync` to encrypt edits.

## Machine setup

- Host selection lives in `justfile` and `nix/flake-modules/darwin.nix`. Nix owns packages in `nix/profiles/` and modules. Homebrew owns `Brewfile` and `Brewfile.<host>`.
- Register `bin/files/` scripts intended for `~/.local/bin` in `nix/home-manager/config/xdg.nix`.
- Consult [the reference](docs/dotfiles-reference.md) as needed for layering, signing keys, secrets, bootstrap, and rollbacks.
