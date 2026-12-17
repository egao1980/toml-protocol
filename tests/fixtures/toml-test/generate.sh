#!/usr/bin/env bash
# Freeze the TOML 1.0.0 cases of the official toml-test suite.
# Usage: tests/fixtures/toml-test/generate.sh [tag]   (needs gh, tar)
set -euo pipefail

tag="${1:-v2.2.0}"
here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

gh api "repos/toml-lang/toml-test/tarball/${tag}" > "$tmp/t.tgz"
tar -xzf "$tmp/t.tgz" -C "$tmp"
src="$(find "$tmp" -mindepth 1 -maxdepth 1 -type d -name 'toml-lang-toml-test-*')"

rm -rf "$here/valid" "$here/invalid"
(cd "$src/tests" && while IFS= read -r f; do
   mkdir -p "$here/$(dirname "$f")"
   cp "$f" "$here/$f"
 done < files-toml-1.0.0)
cp "$src/tests/files-toml-1.0.0" "$here/files-toml-1.0.0"
cp "$src/LICENSE" "$here/LICENSE"
printf "%s\n" "* -text" > "$here/.gitattributes"
printf '%s\n' "toml-test ${tag} ($(basename "$src")), TOML 1.0.0 cases" > "$here/VERSION"
