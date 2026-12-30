#!/bin/sh
# Run with: sh test/config_test.sh "$(cabal list-bin exe:hadolint)"
set -eu

bin=$1
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cd "$tmp"

hadolint() {
  env -i HOME="$tmp" PATH="$PATH" "$bin" "$@"
}

# JSON would produce a report even for a clean Dockerfile.
expect_config_error() {
  if hadolint "$@" --format json Dockerfile >out 2>err; then
    echo "Expected config error for hadolint $*" >&2
    exit 1
  fi
  test ! -s out
  grep -q '^Error parsing your config file' err
  test "$(wc -l <err)" -gt 1
}

echo 'FROM busybox:1.36' >Dockerfile
echo 'gibberish' >config.yaml
expect_config_error --config config.yaml

echo 'ignored: [' >.hadolint.yaml
expect_config_error
expect_config_error --no-fail
hadolint --version >version 2>err
grep -q 'Haskell Dockerfile Linter' version
test ! -s err

: >.hadolint.yaml
expect_config_error
echo '{}' >.hadolint.yaml
hadolint Dockerfile
