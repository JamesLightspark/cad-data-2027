#!/usr/bin/env bash
# Priority-tranche exit test (docs/implementation-plan.md): run the Haskell NAR
# loader on the 15 largest client units and compare it with the Python
# prototype's output, unit by unit. Prints PASS/FAIL per unit and writes
# compare_report.txt into the new output folder.
#
#   scripts/exit-test.sh [PROTOTYPE_DIR]    default: ~/Projects/cad-data-2027/cad2027
set -euo pipefail
cd "$(dirname "$0")/.."
proto="${1:-$HOME/Projects/cad-data-2027/cad2027}"
units=R001,R002,R003,R004,R005,R006,R007,R008,R010,R029,R030,R032,R036,R037,R038
zip="$(ls -1 "$proto"/raw/NAR_*.zip | sort -r | head -n 1)"
out="data/exit-test-$(date +%Y%m%d-%H%M%S)"
echo "NAR zip: $zip"
echo "Output:  $out"
stack build
stack exec -- cad-cli nar --zip "$zip" --out "$out" --units "$units" +RTS -s -RTS
stack exec -- cad-cli nar-compare --ours "$out" --theirs "$proto" --units "$units"
