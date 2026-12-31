#!/bin/sh
# Builds and runs the Invoicing scenario runner and the FPCUnit tests under
# Free Pascal (Linux, or Git Bash on Windows; FPC 3.2.2+).
# Run from anywhere; output goes to examples/Compound/Invoicing/FPC/bin.
# Exit code 0 when every check and every test passed.
set -e
HERE=$(cd "$(dirname "$0")" && pwd)
ROOT=$(cd "$HERE/../../../.." && pwd)
# Windows paths and programs under Git Bash; nothing on Linux
. "$ROOT/Tools/fpc-env.sh"
HERE=$(bold_path "$HERE")
ROOT=$(bold_path "$ROOT")
INV="$ROOT/examples/Compound/Invoicing"
OUT="$HERE/bin"
mkdir -p "$OUT"

UNITPATHS=$(find "$ROOT/Source" -type d \
  -not -path '*/Deprecated*' -not -path '*/BoldAwareGUI*' -not -path '*/Unassigned*' \
  -not -path '*/EnvironmentLCL*' -not -path '*/IDELazarus*' \
  -not -path '*/Source/IDE' -not -path '*/Source/FMX' -not -path '*/Source/LCL' \
  | sed 's/^/-Fu/')

# -vm: the warnings, hints and notes bold.inc switches off for Free Pascal (it
# says why), also for the units that do not include it
# shellcheck disable=SC2086
fpc -Mdelphiunicode -vew -vm3018,4055,4104,4105,5024,5027,5033,5057,5091,6058 \
  -Fi"$ROOT/Source/Common/Include" $UNITPATHS \
  -Fi"$INV/Model" -Fu"$INV/Model" -Fu"$INV/Tests" \
  -FE"$OUT" -FU"$OUT" \
  "$HERE/InvoicingFPC.lpr"

# shellcheck disable=SC2086
fpc -Mdelphiunicode -vew -vm3018,4055,4104,4105,5024,5027,5033,5057,5091,6058 \
  -Fi"$ROOT/Source/Common/Include" $UNITPATHS \
  -Fi"$INV/Model" -Fu"$INV/Model" -Fu"$INV/Tests" \
  -FE"$OUT" -FU"$OUT" \
  "$HERE/InvoicingFPCTests.lpr"

set +e
"$OUT/InvoicingFPC" "$INV/Model/Invoicing.bld"
RUNNER=$?
"$OUT/InvoicingFPCTests" --all --format=plain
TESTS=$?
[ $RUNNER -eq 0 ] && [ $TESTS -eq 0 ]
