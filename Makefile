# Makefile of Scheme+ for s7 (s7 11.9 , 14-Dec-2026)
# author: Damien Mattei

# make           : expands every library of Scheme+ in lib/ (tools/make-libraries.scm) : s7 has no syntax-rules , no library , and
#                  expands a macro at each evaluation : the converted programs and the libraries are plain s7 code , without macro
#                  make S7=/path/bin/s7 the first time when s7 is not in the PATH (the path is kept in .s7)
# make test      : the tests (tests/annotation.sh , tests/errors.sh , tests/run-tests.sh , and tests/sweet-testsuite.sh : the
#                  test suite of the sweet-expressions)
# make examples  : converts the examples (examples/Makefile)
# The generated files are in lib/ , in the directories output_files_directory/ and in .s7

SHELL := /bin/bash

S7 := $(or $(S7),$(shell cat .s7 2>/dev/null),s7)

SOURCES := $(wildcard expander/*.scm tools/make-libraries.scm Scheme+.sld Scheme+/*.sld SRFI-105/*.sld SRFI-110/*.sld *-infix2prefix4s7.scm)

all: .s7 lib/tables.scm

.s7:
	@command -v "$(S7)" > /dev/null || { echo "s7 is not found : make S7=/path/of/s7"; exit 1; }
	@echo "$$(command -v "$(S7)")" > .s7

# lib/tables.scm is written the last one
lib/tables.scm: $(SOURCES)
	@mkdir -p lib
	"$(S7)" tools/make-libraries.scm < /dev/null
	@test lib/tables.scm -nt tools/make-libraries.scm

test: all
	tests/annotation.sh
	tests/errors.sh
	tests/run-tests.sh
	tests/sweet-testsuite.sh

examples: all
	$(MAKE) -C examples

.PHONY: all test examples
