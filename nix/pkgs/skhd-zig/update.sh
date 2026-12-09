#!/usr/bin/env nix-shell
#!nix-shell -i bash -p bash nix-update nix curl coreutils nixfmt
# shellcheck shell=bash

set -euo pipefail

attr="${UPDATE_NIX_ATTR_PATH:-skhd-zig}"
pkgdir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

old_version="$(nix-instantiate --eval --strict --json -A "$attr.version" | tr -d '"')"

# Update `version` and `src.hash`; the deps are regenerated below, so skip the build.
nix-update "$attr" --version-regex 'v(.*)' --src-only

new_version="$(nix-instantiate --eval --strict --json -A "$attr.version" | tr -d '"')"
if [[ "$old_version" == "$new_version" ]]; then
	echo "$attr is already at $old_version"
	exit 0
fi

tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

pushd "$tmp" >/dev/null

curl -fsSL "https://raw.githubusercontent.com/jackielii/skhd.zig/v${new_version}/build.zig.zon" \
	-o build.zig.zon

nix run github:Cloudef/zig2nix -- zon2nix build.zig.zon deps.nix
nixfmt deps.nix
mv deps.nix "$pkgdir/deps.nix"

popd >/dev/null
