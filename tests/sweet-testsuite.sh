#!/bin/bash
# sweet-testsuite.sh : the test suite of the sweet-expressions of the project Readable (sweet-testsuite.txt) , on the reader of
# SRFI 110 of Scheme+ for s7 ; make must have been run before. The converted program is in tests/output_files_directory/
cd "$(dirname "$0")" || exit 1
mkdir -p output_files_directory
../curly-infix2prefix4s7 run-sweet-testsuite.scm > output_files_directory/run-sweet-testsuite.scm && ../s7+ output_files_directory/run-sweet-testsuite.scm
