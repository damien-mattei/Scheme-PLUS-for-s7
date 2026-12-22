#!/bin/bash
# errors.sh : the place (line:column) of an error of reading , in the messages of the two parsers , and their exit code 1 ; and the
# directives #!no-sweet , #!curly-infix , #!sweet : the names keep their case
R=$(dirname "$(cd "$(dirname "$0")" && pwd)"); T=$(mktemp -d); trap 'rm -rf "${T:?}"' EXIT; cd "$T" || exit 1
printf '; comment\n\nimport (Scheme+)\n\ndefine a 5\n\ndefine (f x)\n  display x\n  g(x ]\n\ndefine b 6\n' > bracket-sweet+.scm
printf 'import (Scheme+)\n\ndefine a 5\n\ndefine (f x)\n  display {x + }}\n' > brace-sweet+.scm
printf 'import (Scheme+)\n\ndefine (f x)\n  display x\n\t  g x\n   h x\n' > indentation-sweet+.scm
printf '; comment\n\n(import (Scheme+))\n\n(define a 5)\n\n(define (f x)\n  (display x)\n  (g x ])\n\n(define b 6)\n' > bracket+.scm
s=0
check() { # parser file expected-message
  m=$("$R/$1" "$2" 2>&1 > /dev/null); e=$?
  if [ "$m" = "Error: $2:$3" ] && [ $e = 1 ]; then echo "error , $2 : ok"; else echo "error , $2 : FAILED : exit code $e , $m"; s=1; fi
}
check sweet-infix2prefix4s7 bracket-sweet+.scm '9:6: Error: Bad closing character'
check sweet-infix2prefix4s7 brace-sweet+.scm '6:16: Error: Unexpected text after n-expression around character }'
check sweet-infix2prefix4s7 indentation-sweet+.scm '5:3: Error: Inconsistent indentation'
check curly-infix2prefix4s7 bracket+.scm '9:8: Error: Bad closing character'
printf 'define Abc 5\n\n#!no-sweet\n(define (Foo X) (+ X 1))\n#!curly-infix\n(define Y {Abc + 2 * X})\n#!sweet\ndefine Z\n  f(Abc Y)\n' > directives-sweet+.scm
m=$("$R/sweet-infix2prefix4s7" --prefix directives-sweet+.scm | tr -s ' \n' ' ')
if [ "$m" = "(define Abc 5) (define (Foo X) (+ X 1)) (define Y (+ Abc (* 2 X))) (define Z (f Abc Y)) " ]; then echo "directives : ok"
else echo "directives : FAILED : $m"; s=1; fi
exit $s
