#!/usr/bin/env bash
# Runs the dataviz skill's palette validator over the chart palettes in brand.json.
#   tools/validate-palettes.sh /path/to/dataviz/scripts/validate_palette.js
# (The validator ships with the Claude Code "dataviz" skill; it is not vendored here.)
set -u
V="${1:?usage: validate-palettes.sh <path-to-validate_palette.js>}"
cd "$(dirname "$0")/.."
get() { node -e "const b=require('./brand.json');process.stdout.write($1)"; }
CAT_L=$(get "b.color.categorical.light.join(',')")
CAT_N=$(get "b.color.categorical.night.join(',')")
CAT_L3=$(get "b.color.categorical.light.slice(0,3).join(',')")
CAT_N3=$(get "b.color.categorical.night.slice(0,3).join(',')")
DOM=$(get "b.color.domainOrder.map(k=>b.color.domain[k].base).join(',')")
SEQ=$(get "['300','400','500','600','700'].map(k=>b.color.sequential.steps[k]).join(',')")
SEQALL=$(get "Object.values(b.color.sequential.steps).join(',')")
rc=0; runs=0; complete=0
# A required palette passes only when ALL of these hold:
#   * the validator exits 0;
#   * it printed a complete report: the "Palette (...): N slots" header with the number of
#     colours passed in, a [PASS]/[WARN] line for every check of that palette kind, and the
#     "-> ALL CHECKS PASS" verdict.
# The validator only runs its CLI when its file is named validate_palette.js, so a renamed or
# missing file prints nothing and exits 0. Without the report check that looked like a pass.
CAT_CHECKS=("Lightness band" "Chroma floor" "CVD separation" "Normal-vision floor" "Contrast vs surface")
ORD_CHECKS=("Lightness monotone" "Adjacent ΔL" "Light-end contrast" "Single hue")
run() {
  echo; echo "\$ node validate_palette.js $*"
  runs=$((runs + 1))
  local out st n checks problem="" c
  out=$(node "$V" "$@" 2>&1); st=$?
  grep -v '^  scope:' <<<"$out"
  n=$(awk -F, '{print NF}' <<<"$1")
  if [[ " $* " == *" --ordinal "* ]]; then checks=("${ORD_CHECKS[@]}"); else checks=("${CAT_CHECKS[@]}"); fi
  [ "$st" -ne 0 ] && problem+=" exit status $st;"
  grep -Eq "^Palette \(.*\): $n slots\$" <<<"$out" || problem+=" no 'Palette (...): $n slots' header;"
  for c in "${checks[@]}"; do
    grep -Eq "^  \[(PASS|WARN)\] $c( |\$)" <<<"$out" || problem+=" no passing '$c' line;"
  done
  grep -q 'ALL CHECKS PASS' <<<"$out" || problem+=" no 'ALL CHECKS PASS' verdict;"
  if [ -n "$problem" ]; then echo "  !! required palette not validated:$problem"; rc=1; else complete=$((complete + 1)); fi
}
[ -f "$V" ] || { echo "validator not found: $V"; echo "RESULT: FAILED - validator did not run"; exit 2; }
echo "## Categorical (lines / hubs), light surface - adjacent pairs";      run "$CAT_L" --mode light --surface "#FFFFFF"
echo "## Categorical, Arco page surface #F9FBFD";                          run "$CAT_L" --mode light --surface "#F9FBFD"
echo "## Categorical, sunken surface #F1F4F8";                            run "$CAT_L" --mode light --surface "#F1F4F8"
echo "## Categorical, night surface (navy board / night map)";             run "$CAT_N" --mode dark --surface "#151B42"
echo "## Map arcs: first three slots, all pairs (light)";                  run "$CAT_L3" --mode light --surface "#FFFFFF" --pairs all
echo "## Map arcs: first three slots, all pairs (night)";                  run "$CAT_N3" --mode dark --surface "#151B42" --pairs all
echo "## Freight classes on the trailer floor plan (standard, ADR, HACCP, wine), all pairs"; run "$DOM" --mode light --surface "#FFFFFF" --pairs all
echo "## Utilisation ramp, ordinal use (steps 300-700)";                   run "$SEQ" --ordinal
# informational only: a continuous ramp is expected to fail the ordinal light-end check, so it does not affect rc
echo "## Utilisation ramp, full sequential 100-700 (informational; light end recedes by design, ordinal light-end FAIL expected)"; node "$V" "$SEQALL" --ordinal | grep -v '^  scope:'
echo
if [ "$rc" -eq 0 ] && [ "$complete" -eq "$runs" ] && [ "$runs" -eq 8 ]; then
  echo "RESULT: all required palettes pass ($complete of $runs complete reports)"
else
  echo "RESULT: FAILED - $complete of $runs required palettes produced a complete passing report"; rc=1
fi
exit $rc
