#!/bin/bash
set -euo pipefail

# Creates a password protected (AES-256, encrypted file names) 7z archive of ~
# without caches, toolchains, SDKs and build artifacts.
# Usage: backup-home.sh [target-dir]   (default: /tmp)
# Excluded paths that don't exist on a machine are simply ignored.

if [ ! -x "$(command -v 7z)" ]; then
    echo "Error: 7z not found. Install p7zip-full (Debian/Ubuntu), p7zip (Arch) or 7zip." >&2
    exit 1
fi

TARGET_DIR="${1:-/tmp}"
if [ ! -d "$TARGET_DIR" ] || [ ! -w "$TARGET_DIR" ]; then
    echo "Error: $TARGET_DIR is not a writable directory" >&2
    exit 1
fi
TARGET_DIR="$(cd "$TARGET_DIR" && pwd)"
OUT="$TARGET_DIR/home-backup-$(hostname)-$(date +%Y-%m-%d).7z"

# Excluded relative to ~ (anchored at home root, wildcards allowed)
ROOT_EXCLUDES=(
    # Caches and trash
    .cache .local/share/Trash ".var/app/*/cache"
    # Dropbox client (synced data itself is kept)
    .dropbox .dropbox-dist
    # Language toolchains and package caches
    .ghcup .stack .cabal .npm .npm-global .nvm .m2 .gradle .ivy2 .sbt
    .cargo .rustup .pyenv .conda .elm
    # Android, IDEs, editor plugins
    Android .android .android-sdk ".AndroidStudio*" ".IdeaIC*"
    .local/share/JetBrains .vscode/extensions .vim/plugged
    # Reinstallable apps, games, VMs
    snap .steam .wine "VirtualBox VMs"
)

# Excluded by name at any depth
ANY_EXCLUDES=(
    node_modules .stack-work dist-newstyle elm-stuff .venv __pycache__
    .dropbox.cache Cache "Code Cache" GPUCache
    "*.iso" "*.deb" "*.rpm" "*.AppImage"
)

ARGS=()
for p in "${ROOT_EXCLUDES[@]}"; do ARGS+=("-x!$p"); done
for p in "${ANY_EXCLUDES[@]}"; do ARGS+=("-xr!$p"); done

# Don't back up the archive into itself when target is inside ~
if [[ "$OUT" == "$HOME"/* ]]; then
    ARGS+=("-x!${OUT#"$HOME"/}")
fi

# /tmp is often tmpfs (RAM) or on the root partition, so show the free space
echo ">> Free space in $TARGET_DIR (backup is usually tens of GB):"
df -h "$TARGET_DIR"

echo ">> Writing $OUT"
cd ~
# -p: ask for password, -mhe: encrypt file names, -mx=1: fast (mostly media)
# -snl: store symlinks as links (don't follow e.g. .nix-profile into /nix)
7z a -p -mhe=on -mx=1 -snl "$OUT" . "${ARGS[@]}"

echo ">> Verifying"
7z t "$OUT"
ls -lh "$OUT"
