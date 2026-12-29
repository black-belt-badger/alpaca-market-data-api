#!/usr/bin/env bash
# Build the archived application against the archived library, then run the
# installed executable without the checkout, credentials or runtime fixtures.
set -euo pipefail

root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
work="$(mktemp -d "${TMPDIR:-/tmp}/alpaca-market-data-api.XXXXXXXX")"
work="$(cd "$work" && pwd)"
trap 'rm -rf -- "$work"' EXIT
mkdir "$work/archive" "$work/source" "$work/bin" "$work/empty"
package=alpaca-market-data-api
consumer=$package-offline-consumer

cp "$root/$package.cabal" "$work/expected.cabal"
(cd "$root" && stack --stack-yaml stack.yaml --hpack-force sdist . --tar-dir "$work/archive")
shopt -s nullglob
archives=("$work/archive/$package"-*.tar.gz)
if (( ${#archives[@]} != 1 )); then
  echo "Expected exactly one $package source archive" >&2
  exit 1
fi
tar -xzf "${archives[0]}" -C "$work/source"
source_dir="${archives[0]##*/}"
source_dir="${source_dir%.tar.gz}"
src="$work/source/$source_dir"
cmp "$work/expected.cabal" "$src/$package.cabal"

cp -R "$src/examples/offline-consumer" "$work/consumer"
cp "$src/stack.yaml.lock" "$work/consumer/"
# The shipped Stack project has one local package (.). Add the unpacked API
# to the consumer's project and keep the shipped snapshot and lock.
cp "$src/stack.yaml" "$work/consumer/"
printf '  - ../source/%s\n' "$source_dir" >> "$work/consumer/stack.yaml"
(
  cd "$work/consumer"
  PATH="$work/bin:$PATH" stack --stack-yaml stack.yaml --local-bin-path "$work/bin" --hpack-force \
    install "$consumer" --ghc-options=-Werror
)
cmp "$work/expected.cabal" "$src/$package.cabal"
(cd "$work/empty" && env -i "$work/bin/$consumer")
