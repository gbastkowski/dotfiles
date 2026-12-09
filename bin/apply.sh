#!/usr/bin/env bash
set -euo pipefail

DOTFILES="$(cd "$(dirname "$0")/.." && pwd)"

PATH="$HOME/.nix-profile/bin:/nix/var/nix/profiles/default/bin:$PATH"

host="${DOTFILES_HOSTNAME:-$(hostname -s)}"

case "$host" in
  deess1mac*) target="ista-dotfiles" ;;
  akiko*)     target="akiko-dotfiles" ;;
  *) echo "unknown host: $host; set DOTFILES_HOSTNAME"; exit 1 ;;
esac

# Apps can replace managed links with writable files between switches.
# Give each switch its own backup suffix so prior backups stay intact.
backup_extension="backup-$(date -u +%Y%m%dT%H%M%SZ)-$$"
exec home-manager switch -b "$backup_extension" --flake "${DOTFILES}#${target}" "$@"
