#!/bin/sh
# Checks the one define that must differ between Bold's design-time packages
# and everything else (#85):
#   - every Delphi design-time package (packages/Delphi*/dclBold*.dproj)
#     compiles Bold with NoObjectSpaceTransactions, declared in the Base
#     property group that every configuration and platform inherits (the
#     only place TMS Smart Setup's .dproj reader accepts it), and no later
#     group sets DCC_Define without $(DCC_Define), which would drop it;
#   - bold.inc does not define it, so applications, examples and the tests
#     keep object-space transactions (rollback and undo).
# The define changes the interface of TBoldSystem (CanCommit and
# CopyMemberToRollBackBuffer go), so a package without it compiles units that
# differ from its siblings'. The 12.3 project lost it twice, the second time
# in a version-stamping commit (fixed in cd2b5c4 and f238a01). The Lazarus
# packages do not use the define: Delphi and Free Pascal share no compiled
# units.
#
# Usage: sh packages/check_package_defines.sh [repository root]
# Run from anywhere; the root defaults to the parent of this folder. Exit code
# 0 when every check passed. Used by CI (.github/workflows/fpc-tests.yml).
set -u
ROOT=${1:-$(cd "$(dirname "$0")/.." && pwd)}
DEFINE=NoObjectSpaceTransactions
BASE_GROUP="<PropertyGroup Condition=\"'\$(Base)'!=''\">"
failures=0
packages=0

for dproj in "$ROOT"/packages/Delphi*/dclBold*.dproj; do
  [ -f "$dproj" ] || continue
  packages=$((packages + 1))
  name=${dproj#"$ROOT"/}
  if ! awk -v group="$BASE_GROUP" -v define="$DEFINE" '
      index($0, group) { inbase = 1; next }
      inbase && index($0, "</PropertyGroup>") { inbase = 0 }
      inbase && index($0, "<DCC_Define>") && index($0, define) { found = 1 }
      END { exit found ? 0 : 1 }' "$dproj"; then
    if grep -q "$DEFINE" "$dproj"; then
      echo "FAIL $name: $DEFINE is outside the Base property group ($BASE_GROUP), where TMS Smart Setup cannot read it (f238a01)"
    else
      echo "FAIL $name: $DEFINE is missing"
    fi
    failures=$((failures + 1))
  fi
  overriding=$(grep -n '<DCC_Define>' "$dproj" | grep -v '\$(DCC_Define)')
  if [ -n "$overriding" ]; then
    echo "FAIL $name: a DCC_Define without \$(DCC_Define) drops the inherited $DEFINE:"
    echo "$overriding"
    failures=$((failures + 1))
  fi
done

if [ "$packages" -eq 0 ]; then
  echo "FAIL no packages/Delphi*/dclBold*.dproj under $ROOT"
  failures=$((failures + 1))
fi

INC="$ROOT/Source/Common/Include/bold.inc"
if [ ! -f "$INC" ]; then
  echo "FAIL $INC not found"
  failures=$((failures + 1))
elif grep -n -i -E "\{\\\$DEFINE[[:space:]]+$DEFINE[[:space:]]*\}" "$INC"; then
  echo "FAIL Source/Common/Include/bold.inc defines $DEFINE: runtime builds would lose rollback and undo"
  failures=$((failures + 1))
fi

if [ "$failures" -eq 0 ]; then
  echo "OK $packages design-time packages define $DEFINE in their Base group; bold.inc leaves it off"
  exit 0
fi
exit 1
