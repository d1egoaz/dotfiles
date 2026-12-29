# Verify a signed commit

```sh
git verify-commit HEAD
git show --stat --oneline HEAD
git log -1 --format=%B | git interpret-trailers --parse
```

Compare the parsed trailer with the exact model and tool.

## If signing fails on macOS

Check the configured public key and compare the session agent with the
native macOS agent. GitHub transport may use 1Password independently.

```fish
git config --path --get user.signingkey
ssh-add -l
set sock (launchctl getenv SSH_AUTH_SOCK)
test -S "$sock"; and env SSH_AUTH_SOCK="$sock" ssh-add -l
```

If the native agent holds the configured key, retry the original signed
command with `env SSH_AUTH_SOCK="$sock"` in fish. First confirm the failed
attempt didn't create a commit. Leave the signer and global environment alone.

For a missing passphrase-protected key, the user enrolls the matching
private key once with `ssh-add --apple-use-keychain <private-key>` through
the native agent. See `~/dotfiles/docs/dotfiles-reference.md` for host
identities. The personal mini uses a bot key without Keychain enrollment.
