#!/usr/bin/env bash
#
# Check the recordings in docs/traces.txt against real Haskell, in two ways:
#
# 1. haskell/Reference.hs must record exactly the same events.
# 2. Each program's label, such as "fData (MkData undefined)", must itself be valid
#    Haskell that prints the same text and ends in the same way. This shows that the
#    labels in the pictures describe the code that was recorded.
#
# Neither runghc nor "ghc -e" optimizes. That matters, because optimized code may
# evaluate things earlier.
#
# Run it from anywhere. It needs ghc and runghc.

set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."

readonly traces=docs/traces.txt
readonly reference=haskell/Reference.hs

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

echo "Comparing with GHC $(ghc --numeric-version)."
runghc "$reference" > "$work/recorded.txt"
if ! diff "$traces" "$work/recorded.txt"; then
  echo "The recordings differ from those of GHC." >&2
  exit 1
fi
echo "The recordings are identical to those of GHC."

# Evaluate one label without probes. Writes "<printed text>|<ending>".
evaluate_label() {
  local label=$1 printed
  if printed=$(ghc -e "print ($label)" "$reference" 2> "$work/errors.txt"); then
    printf '%s|finished\n' "$printed"
  elif grep -q 'Prelude\.undefined' "$work/errors.txt"; then
    printf '%s|crashed: Prelude.undefined\n' "$printed"
  else
    cat "$work/errors.txt" >&2
    printf '%s|failed for another reason\n' "$printed"
  fi
}

label=""
printed=""
checked=0

# A label starts in the first column. Its events are indented by two spaces, and the
# last of them says how the program ended. IFS= keeps the indentation.
while IFS= read -r line; do
  case $line in
    "  print "*) printed+=${line#"  print "} ;;
    "  begin "* | "  return "* | "  crash "*) ;;
    "  finished" | "  crashed: "*)
      expected="$printed|${line#"  "}"
      actual=$(evaluate_label "$label")
      if [[ $actual != "$expected" ]]; then
        printf 'The label does not match its recording: %s\n  recorded: %s\n  label:    %s\n' \
          "$label" "$expected" "$actual" >&2
        exit 1
      fi
      checked=$((checked + 1))
      ;;
    "  "*)
      echo "Unexpected line in $traces: $line" >&2
      exit 1
      ;;
    *)
      label=$line
      printed=""
      ;;
  esac
done < "$traces"

if ((checked == 0)); then
  echo "No programs found in $traces." >&2
  exit 1
fi
echo "All $checked labels behave as recorded."
