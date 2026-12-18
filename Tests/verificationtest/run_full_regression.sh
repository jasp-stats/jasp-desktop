#!/usr/bin/env bash
#
# Full-testmode orchestrator: the unit-test executables, the
# jasp-verification-project comparison and the data-library check, with one
# consolidated report. See full_regression.py --help and README.md.
#
# Usage:  Tests/verificationtest/run_full_regression.sh [full_regression.py args...]
#   e.g.  Tests/verificationtest/run_full_regression.sh --skip-unit-tests

set -uo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
exec python3 "$HERE/full_regression.py" "$@"
