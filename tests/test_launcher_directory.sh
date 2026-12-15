#!/usr/bin/env bash
set -euo pipefail

repo="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/pinned toolchain"
cat > "$tmp/pinned toolchain/sbcl" <<'MOCK'
#!/usr/bin/env bash
set -eu
test "$#" -eq 2 && test "$1" = --script && test -f "$2"
printf '%s\n' "ran test suite via configured SBCL" > "$ATHANOR_LAUNCHER_PROBE"
MOCK
chmod +x "$tmp/pinned toolchain/sbcl"

cd "$tmp"
ATHANOR_LAUNCHER_PROBE="$tmp/ran" SBCL="./pinned toolchain/sbcl" \
  "$repo/bin/athanor" --test
test "$(cat "$tmp/ran")" = "ran test suite via configured SBCL"
