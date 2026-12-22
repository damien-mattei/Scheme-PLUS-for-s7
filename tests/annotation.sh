#!/bin/bash
# annotation.sh : the program annotation/prog+.scm (ANNOTATION-ON) and its library , converted , then run by s7 ,
# must print expected.txt , or expected-gmp.txt with s7 compiled with GMP
D=$(cd "$(dirname "$0")" && pwd); R=$(dirname "$D")
T=$(mktemp -d); trap 'rm -rf "${T:?}"' EXIT; cd "$T" || exit 1; mkdir -p my
"$R/curly-infix2prefix4s7" "$D/annotation/lib+.sld" > my/lib.sld && "$R/curly-infix2prefix4s7" -I "$PWD" "$D/annotation/prog+.scm" > prog.scm || exit 1
echo "(exit (if (provided? 'gmp) 1 0))" > gmp.scm; "$R/s7+" gmp.scm && expected=expected.txt || expected=expected-gmp.txt # exact big integers
timeout 100 "$R/s7+" prog.scm < /dev/null > out 2>&1
if diff "$D/annotation/$expected" out > d; then echo "annotation : ok"; else echo "annotation : FAILED"; head -12 d; exit 1; fi
