#!/usr/bin/env bash
#
# Check that the script of the lesson page works. This opens docs/index.html straight from
# disk in headless Chrome, as a reader might, and looks for what only the script can add.
#
# Run it from anywhere. It needs Chrome. Set CHROME if it is not in one of the usual places.

set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."

find_chrome() {
  local candidate
  for candidate in "${CHROME:-}" google-chrome chromium \
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"; do
    if [[ -n $candidate ]] && command -v "$candidate" > /dev/null; then
      printf '%s\n' "$candidate"
      return
    fi
  done
  echo "Chrome was not found. Set CHROME to its path." >&2
  return 1
}

chrome=$(find_chrome)
work=$(mktemp -d)
trap 'rm -rf "$work" 2> /dev/null || true' EXIT

"$chrome" --headless --disable-gpu --user-data-dir="$work/profile" \
  --dump-dom "file://$PWD/docs/index.html" > "$work/page.html" 2> "$work/chrome.txt"

for expected in '>Play</button>' 'What will happen?' 'class="prediction"'; do
  if ! grep -qF "$expected" "$work/page.html"; then
    echo "The script did not add this to the page: $expected" >&2
    tail -n 20 "$work/chrome.txt" >&2
    exit 1
  fi
done
echo "The script runs, and the laboratory is ready."
