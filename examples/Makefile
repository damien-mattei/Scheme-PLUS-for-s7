# Makefile of the examples of Scheme+ for s7
# author: Damien Mattei

# make : converts the Scheme+ files of this directory (*+.scm) in output_files_directory/ (the files *-sweet+.scm , written
#        in sweet-expressions (SRFI 110) , with sweet-infix2prefix4s7 , the other ones with curly-infix2prefix4s7) : a program
#        NAME+.scm gives output_files_directory/NAME.scm , the library matrix-by-vectors+.scm gives
#        output_files_directory/lib/matrix-by-vectors.sld
# make sssdyna : runs the program SssDyna (the subset sum problem)
# make sweet   : runs the program example-sweet (written in sweet-expressions , SRFI 110)
# make retro   : runs the program of the back propagation v3 (by vectors , translated from Scheme+ for Racket , the library
#                of matrices (matrix-by-vectors) , a record , a fixed seed) : 3 to 4 minutes
# make must have been run first in the directory SCHEME_PLUS_FOR_S7
# The benchmarks are in benchmarks/ (benchmarks/run-benchmarks.sh).

SHELL := /bin/bash

# the directory of Scheme+ for s7
SCHEME_PLUS_FOR_S7 = ..
SP := $(abspath $(SCHEME_PLUS_FOR_S7))

PARSER = $(SP)/curly-infix2prefix4s7
SWEET_PARSER = $(SP)/sweet-infix2prefix4s7

# sub directory where the converted files are written
OUT = output_files_directory

RETRO = exo_retropropagationNhidden_layers_matrix_v3_by_vectors4s7
PROGRAMS = SssDyna example-sweet $(RETRO)
LIBRARY = matrix-by-vectors

all: $(addprefix $(OUT)/,$(addsuffix .scm,$(PROGRAMS)))

.SECONDARY:
# an empty file after an error is not kept
.DELETE_ON_ERROR:

$(OUT)/lib:
	mkdir -p $@

# the library of matrices is written in the converted program that imports it (-I : where the parser finds it)
$(OUT)/$(RETRO).scm: $(OUT)/lib/$(LIBRARY).sld

# a file in sweet-expressions (the rule with the shorter stem is chosen by make)
$(OUT)/%-sweet.scm: %-sweet+.scm | $(OUT)/lib
	@echo CONVERTING $< :
	$(SWEET_PARSER) $< > $@

$(OUT)/%.scm: %+.scm | $(OUT)/lib
	@echo CONVERTING $< :
	$(PARSER) -I $(OUT)/lib $< > $@

$(OUT)/lib/%.sld: %+.scm | $(OUT)/lib
	@echo CONVERTING $< :
	$(PARSER) $< > $@

sssdyna: $(OUT)/SssDyna.scm
	$(SP)/s7+ $<

sweet: $(OUT)/example-sweet.scm
	$(SP)/s7+ $<

retro: $(OUT)/$(RETRO).scm
	$(SP)/s7+ $<

.PHONY: all sssdyna sweet retro
