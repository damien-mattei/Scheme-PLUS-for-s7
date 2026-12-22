#!/bin/bash
# run-tests.sh : the tests of Scheme+ for s7
# each tests/NAME+.scm (Scheme+) is converted by curly-infix2prefix4s7 (sweet-infix2prefix4s7 for the files NAME-sweet+.scm ,
# written in sweet-expressions) , then run by s7 ; the failed checks are printed (tests/rackunit.sld) , then the counts of each
# test. The tests run at the same time (JOBS , by default 4).
# make must have been run before ; s7 is the one given to make , or S7=/path/of/s7
# Usage : tests/run-tests.sh [NAME ...]   (default : all the tests)
export R=$(cd "$(dirname "$0")/.." && pwd)
export T=$(mktemp -d); trap 'rm -rf "${T:?}"' EXIT
cp "$R/tests/s7-differences.scm" "$T/" # the known differences of s7 , counted apart
one() {
  n=$1; cd "$T" || exit 1
  case $n in *-sweet) parser=sweet-infix2prefix4s7 ;; *) parser=curly-infix2prefix4s7 ;; esac
  # the library (tests rackunit) is found by -I
  "$R/$parser" -I "$R" "$R/tests/$n+.scm" > "$n.scm" 2> "$n.err" || { echo "$n : the conversion failed"; tail -5 "$n.err"; return 1; }
  timeout 300 "$R/s7+" "$n.scm" < /dev/null > "$n.out" 2>&1
  e=$?; cat "$n.out"; grep -q ' checks passed , 0 failed' "$n.out" && [ $e = 0 ]
}
export -f one
names="$*"; [ -z "$names" ] && names=$(cd "$R/tests" && ls *+.scm | sed 's/+\.scm$//')
# the output of a test is printed when it is finished
printf '%s\n' $names | xargs -P "${JOBS:-4}" -I{} bash -c 'o=$(one "$1"); s=$?; printf "%s\n" "$o"; exit $s' _ {}
[ $? = 0 ]
