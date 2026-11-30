#!/usr/bin/env bash
# GHCi with the library and test suite loaded.
set -euo pipefail
cd "$(dirname "$0")/.."
stack ghci cad-data:lib cad-data:test:cad-data-test
