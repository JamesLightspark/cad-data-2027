#!/usr/bin/env bash
# Build everything (including tests) and run the test suite.
set -euo pipefail
cd "$(dirname "$0")/.."
stack build --test --no-run-tests
stack test
