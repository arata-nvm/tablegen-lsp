#!/usr/bin/env bash
# Bump the release version, commit it and create the release tag.
# Pushing the tag triggers .github/workflows/release.yml.
#
# usage: scripts/bump-version.sh <X.Y.Z>
set -euo pipefail

version="${1:-}"
# Same pattern as the tag trigger in release.yml.
if [[ ! "${version}" =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]]; then
  echo "usage: $0 <X.Y.Z>" >&2
  exit 1
fi

cd "$(git rev-parse --show-toplevel)"

# The release commit is made with `git commit -a`, so nothing else may be pending.
if [[ -n "$(git status --porcelain)" ]]; then
  echo "error: working tree is not clean" >&2
  exit 1
fi

# Cargo.toml ([workspace.package] version) and Cargo.lock (no build).
sed -i.bak "/^\[workspace\.package\]/,/^\[/ s/^version = \".*\"/version = \"${version}\"/" Cargo.toml
rm Cargo.toml.bak
# Same check as release.yml.
if ! grep -q "^version = \"${version}\"$" Cargo.toml; then
  echo "error: failed to update version in Cargo.toml" >&2
  exit 1
fi
cargo update --workspace

# vscode/package.json and package-lock.json (no install).
(cd vscode && npm version "${version}" --no-git-tag-version)

git commit -am "chore: release ${version}"
git tag -a "${version}" -m "${version}"

echo "To release: git push origin HEAD ${version}"
