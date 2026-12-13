#!/usr/bin/env bash
#
# Thin wrapper that runs the jasp-verification-project's own verification
# harness (its run_verification.py) against this build's JASP.
#
# The harness lives in the verification repo itself (submodule
# Tests/verificationtest/jasp-verification-project) so that new verification
# files contributed there travel with the machinery that checks them; this
# wrapper only checks the prerequisites, translates the exit code and provides
# the ctest entry point.
#
# Usage:  Tests/verificationtest/run_verification.sh [run_verification.py args...]
#   e.g.  Tests/verificationtest/run_verification.sh --only Friedman --parallel 2
#
# Exit codes: 0 = pass or skipped (prerequisites missing), 1 = verification
# failures, 2 = configuration error.

set -uo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(dirname "$(dirname "$HERE")")"

JASP_BIN="${JASP_BIN:-$REPO/build/Desktop/JASP}"
PYTHON="${PYTHON:-python3}"
REPORT="${VERIFICATION_REPORT:-$REPO/build/verificationtest-runs/report.json}"

SUBMODULE="$HERE/jasp-verification-project"

if [[ ! -f "$SUBMODULE/run_verification.py" ]]; then
	echo "SKIP: $SUBMODULE is not cloned (git submodule update --init Tests/verificationtest/jasp-verification-project)"
	exit 0
fi

if [[ ! -x "$JASP_BIN" ]]; then
	echo "SKIP: JASP binary not found at $JASP_BIN (build it with: cmake --build $REPO/build --target JASP)"
	exit 0
fi

mkdir -p "$(dirname "$REPORT")"

ARGS=("--jasp" "$JASP_BIN" "--output" "$REPORT")
for arg in "$@"; do
	# The report/output and jasp binary are ours to choose; pass the rest through.
	case "$arg" in
		--jasp|--output) shift 2 ;;  # consume "<flag> <value>" pairs
		--jasp=*|--output=*) ;;
		*) ARGS+=("$arg") ;;
	esac
done

"$PYTHON" "$SUBMODULE/run_verification.py" "${ARGS[@]}"
exit $?
