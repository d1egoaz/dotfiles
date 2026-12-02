{
  pkgs,
  machineConfig,
  profile,
  ...
}:

{
  # ============================================================================
  # Environment Variables and Session Configuration
  # ============================================================================

  home.sessionVariables = {
    # Editor configuration
    EDITOR = "emacsclient -r -a emacs";
    VISUAL = "emacsclient -r -c -a emacs";
    ALTERNATE_EDITOR = "vim";
    PAGER = "less";
    LESS = "-R -X -F"; # -X: no alternate screen (preserves scrollback), -F: quit if fits, -R: colors
    KUBECOLOR_PAGER = ""; # disable kubecolor's pager, let output stay in scrollback
    MANPAGER = "bat";

    # Locale settings
    LANG = "en_US.UTF-8";
    LC_ALL = "en_US.UTF-8";
    LC_CTYPE = "en_US.UTF-8";

    # Development environment
    GOPRIVATE = machineConfig.go_private;
    # User-writable npm global installs for Nix-managed Node.js
    NPM_CONFIG_PREFIX = "$HOME/.local/share/npm-global";

    # T3 Code
    T3CODE_TELEMETRY_ENABLED = "false";

    # Kubernetes
    KUBECONFIG = "$HOME/.kube/config";

    # Silence zoxide's init-order doctor in every shell, including agent snapshots
    _ZO_DOCTOR = "0";

    # Spell checker for emacs
    ASPELL_CONF = "dict-dir ${pkgs.aspellDicts.en}/lib/aspell";

    # Active profile for conditional scripts
    PROFILE = profile;

    # 1Password configuration (for scripts that need op access)
    OP_ACCOUNT = machineConfig.op_account;
    OP_VAULT = machineConfig.op_vault;

    # Do not override the macOS login session's native SSH_AUTH_SOCK. GitHub
    # SSH operations retain their explicit 1Password IdentityAgent in
    # programs.nix; commit signing uses the native macOS agent.

    # SOPS age key. Home Manager's xdg.enable exports XDG_CONFIG_HOME, which
    # makes sops look in ~/.config/sops/age/keys.txt instead of the macOS
    # default under ~/Library/Application Support. Pin the real location so
    # interactive `sops` works without per-script overrides.
    SOPS_AGE_KEY_FILE = "$HOME/Library/Application Support/sops/age/keys.txt";

    # Homebrew
    HOMEBREW_NO_ANALYTICS = "1";
    HOMEBREW_NO_INSECURE_REDIRECT = "1";
    # HOMEBREW_CASK_OPTS = "--require-sha";
    HOMEBREW_NO_ENV_HINTS = "1";
  }
  // (
    if machineConfig.emacs_additional_dir != "" then
      { EMACS_ADDITIONAL_DIR = machineConfig.emacs_additional_dir; }
    else
      { }
  );

  home.sessionPath = [
    "/opt/homebrew/bin"
    "$HOME/.local/share/npm-global/bin"
    "$HOME/.local/bin"
    "$HOME/.nix-profile/bin"
    "/etc/profiles/per-user/$USER/bin"
    "/run/current-system/sw/bin"
    "/nix/var/nix/profiles/default/bin"
  ];
}
