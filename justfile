# ============================================================================
# TL;DR: Just Syntax Reference
# ============================================================================
#
# Basic recipe:               recipe-name:
# With parameters:            recipe-name PARAM:
# Recipe dependencies:        recipe: dep1 dep2
# Private recipe:             _recipe-name:        (hidden from --list)
#
# Commands:
#   @command                  Silent (don't echo command)
#   command                   Normal (shows command being run)
#   #!/usr/bin/env bash       Shebang for multi-line shell scripts
#
# Variables:
#   var := "value"            Assignment
#   var := `command`          Command execution (backticks)
#   {{var}} or {{PARAM}}      Variable/parameter interpolation
#
# Conditionals:
#   var := if condition { "a" } else { "b" }
#
# Examples from this file:
#   _host := if `whoami` == "diego" { "personal" } else { "office" }
#   @echo "Silent message"
#   just _private-recipe {{_host}}
#   lint: fmt check    (runs fmt, then check)
# ============================================================================
# Nix System Management
# ============================================================================

# Default recipe - show available commands
default:
    @just --list

# Install Nix package manager on a new machine
install-nix:
    @echo "🚀 Installing Nix package manager..."
    curl --proto '=https' --tlsv1.2 -sSf -L https://install.determinate.systems/nix | sh -s -- install

# Old generations are GC roots; without pruning them the store only grows.
# sudo prunes the system profile, the second run prunes the user profiles.

# Delete generations older than 14 days, then garbage collect the nix store
gc:
    sudo nix-collect-garbage --delete-older-than 14d
    nix-collect-garbage --delete-older-than 14d
    @echo "✅ Garbage collection completed successfully!"

_routine_flake_inputs := "darwin flake-parts home-manager nixpkgs treefmt-nix"

# Update one or more flake inputs with the GitHub token required on office hosts.
[private]
_flake-update inputs:
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ "{{ _host }}" == "office-mbp" ]]; then
      if [[ -z "${OP_ACCOUNT:-}" || -z "${OP_VAULT:-}" ]]; then
        echo "OP_ACCOUNT/OP_VAULT not set. Run 'just switch' first to export them."
        exit 1
      fi
      github_token=$({{ _op_homebrew_token }})
      NIX_CONFIG="access-tokens = github.com=$github_token" nix flake update --flake ./nix --refresh {{ inputs }}
    else
      nix flake update --flake ./nix --refresh {{ inputs }}
    fi

# Update routine inputs. Tokyo Night stays pinned until it is explicitly validated.
update:
    just _flake-update "{{ _routine_flake_inputs }}"

# Update Tokyo Night separately and require all flake checks to pass before use.
update-tokyonight:
    just _flake-update tokyonight
    just check

# Clear Nix tarball cache (fixes "Truncated tar archive" errors during flake update)
fix-nix-cache:
    rm -rf ~/.cache/nix/tarball
    @echo "✅ Nix tarball cache cleared. Re-run: just update"

# Format nix files
fmt:
    nix run ./nix#formatter.aarch64-darwin -- -C nix

# Check nix flake
check: fmt audit-test git-signing-test local-state-test t3-theme-test
    nix flake check ./nix --show-trace

# Validate agent settings and test both Codex profiles without activating them
check-agents:
    #!/usr/bin/env bash
    set -euo pipefail
    for settings in config/claude/settings.json config/codex/hooks*.json; do
      jq -es 'length == 1 and (.[0] | type == "object")' "$settings" >/dev/null
    done
    rules=config/codex/rules/10-shared.rules
    codex execpolicy check --rules "$rules" -- git fetch | jq -e '.decision == "allow"' >/dev/null
    codex execpolicy check --rules "$rules" -- git push origin main --force | jq -e '.decision != "allow"' >/dev/null
    tmp="$(mktemp -d)"
    trap 'rm -rf "$tmp"' EXIT
    for host in personal-mini office-mbp; do
      echo "Checking $host"
      # Run only the config generator, with a disposable home and the real source files.
      nix eval --raw "./nix#darwinConfigurations.$host.config" \
        --apply 'cfg: cfg.home-manager.users.${cfg.system.primaryUser}.home.activation.codexConfigProfile.data' > "$tmp/compose"
      mkdir "$tmp/$host"
      ln -s "$PWD" "$tmp/$host/dotfiles"
      HOME="$tmp/$host" bash -eu "$tmp/compose"
      if [[ "$host" == personal-mini ]]; then
        config="$tmp/$host/.codex/config.toml"
        printf '\n[projects."/local/example.repo"]\ntrust_level = "untrusted"\n' >> "$config"
        HOME="$tmp/$host" bash -eu "$tmp/compose"
        taplo get -f "$config" -o json | jq -e '.projects["/local/example.repo"].trust_level == "untrusted"' >/dev/null
      fi
      CODEX_HOME="$tmp/$host/.codex" codex app-server --strict-config --print-startup-config \
        | jq -r '.error.message // empty'
    done

# Test the read-only macOS audit collector without inspecting live machine state
[private]
audit-test:
    PYTHONDONTWRITEBYTECODE=1 python3 tests/test_dotfiles_audit.py

# Verify profile-specific Git signing, local verification, and HTTPS publication wiring.
[private]
git-signing-test:
    PYTHONDONTWRITEBYTECODE=1 python3 tests/test_git_signing.py

# Test include_all local-state resources with a throwaway age key and SOPS file.
[private]
local-state-test:
    PYTHONDONTWRITEBYTECODE=1 python3 tests/test_local_state.py

# Fail when a T3 theme's css differs from config/t3/features.css.
[private]
t3-theme-test:
    python3 -I scripts/t3-theme-features.py --check

# Copy config/t3/features.css into T3 themes (all, or the given ids); then reselect the theme in T3
t3-theme-features *theme_ids:
    python3 -I scripts/t3-theme-features.py {{ theme_ids }}

# Quick format and check
lint: check

# Sync ignored local state into the encrypted SOPS file
local-state-sync:
    @if [ "{{ _host }}" = "office-mbp" ]; then DOTFILES_LOCAL_STATE_PROFILE=office ./bin/files/dotfiles-local-state sync; else echo "local-state-sync: skipped for {{ _host }}; encrypted local state is office-only"; fi

# ============================================================================
# macOS (nix-darwin) Systems
# ============================================================================
# Auto-detect host based on user (1:1 relationship)

[private]
_op_homebrew_token := 'op read "op://$OP_VAULT/Homebrew GitHub Token/credential" --account "$OP_ACCOUNT"'

[private]
_host := if `whoami` == "diego" { "personal-mbp" } else if `whoami` == "diegoalvarez" { "personal-mini" } else if `whoami` == "diego.alvarez" { "office-mbp" } else { error("Unknown user: run `whoami` and add to justfile") }

[private]
_local-state-pre-switch:
    @if [ "{{ _host }}" = "office-mbp" ]; then DOTFILES_LOCAL_STATE_PROFILE=office ./bin/files/dotfiles-local-state pre-switch; fi

# Install nix-darwin (run this first on macOS)
install-darwin:
    @echo "🚀 Installing nix-darwin..."
    @echo "📝 Note: This will prompt for sudo password during system activation"
    sudo nix --extra-experimental-features nix-command --extra-experimental-features flakes run nix-darwin -- switch --flake ./nix#{{ _host }}

# Auto-detect current machine and rebuild (main command)
switch: _local-state-pre-switch
    nh darwin switch ./nix#darwinConfigurations.{{ _host }}

# Quick dry run for the current host
dry-run:
    @echo "🧪 Dry run for {{ _host }} - showing what would change without applying..."
    darwin-rebuild build --flake ./nix#{{ _host }} --dry-run

# Compare this Mac with the selected dotfiles profile without changing either
audit:
    ./bin/files/dotfiles-audit summary

# Write a sanitized comparison snapshot to the Desktop for sharing
audit-export:
    ./bin/files/dotfiles-audit export

darwin-switch: switch

# Install/update from Brewfiles (base + host-specific)

# update and upgrade homebrew packages
brew:
    #!/usr/bin/env bash
    set -euo pipefail
    if [[ "{{ _host }}" == "office-mbp" ]]; then
      if [[ -z "${OP_ACCOUNT:-}" || -z "${OP_VAULT:-}" ]]; then
        echo "❌ OP_ACCOUNT/OP_VAULT not set. Run 'just switch' first to export them."
        exit 1
      fi
      echo "🏢 Work machine detected: setting up Homebrew token from 1Password..."
      export HOMEBREW_GITHUB_API_TOKEN=$({{ _op_homebrew_token }})
      echo "🏢 Upgrading Compass..."
      brew upgrade 1debit/chime/compass
    fi
    brew update
    if [[ -f ./Brewfile ]]; then
      echo "Bundling base Brewfile..."
      brew bundle --file ./Brewfile
    fi
    if [[ -f ./Brewfile.{{ _host }} ]]; then
      echo "Bundling host Brewfile: Brewfile.{{ _host }}..."
      brew bundle --file ./Brewfile.{{ _host }}
    fi
    if command -v mas >/dev/null 2>&1; then
      echo "Upgrading Mac App Store apps..."
      mas upgrade --verbose
    fi
    brew cleanup --prune=all

# List Homebrew packages missing from the Brewfiles; `just brew-prune apply` removes them, zaps cask data, and clears caches
brew-prune mode="preview":
    #!/usr/bin/env bash
    set -euo pipefail
    combined=$(mktemp)
    trap 'rm -f "$combined"' EXIT
    cat ./Brewfile ./Brewfile.{{ _host }} > "$combined"
    if [[ "{{ mode }}" != "apply" ]]; then
      brew bundle cleanup --zap --file "$combined" || true
      echo "Nothing removed. Declare what you want to keep in a Brewfile, then run: just brew-prune apply"
      exit 0
    fi
    brew bundle cleanup --zap --force --file "$combined"
    brew autoremove
    brew cleanup -s --prune=all
    rm -rf "$(brew --cache)/downloads"

# Update, activate, and clean up.
sync:
	HOMEBREW_BUNDLE_CASK_SKIP=1password just update && just switch && just local-state-sync && just gc && just brew
