# Builds the PL/0 validator against the RTK checkout two levels up.
# All Haskell tooling (rtk, alex, happy, and ghc with RTK's package set)
# is taken from the parent project via `cabal exec`.
# The shared generation rules build RTK before running it.
#
# Targets:
#     make build   - generate front end from pl0.pg and build pl0 + test-qq
#     make test    - run the quasi-quotation tests and the parser tests
#     make clean

ROOT := ../..
HERE := tutorials/pl0-compiler
GEN  := gen

GENERATED := $(GEN)/Pl0Lexer.hs $(GEN)/Pl0Parser.hs $(GEN)/Pl0QQ.hs

.PHONY: all build test clean

all: build

include $(ROOT)/rtk.mk

build: pl0 test-qq

$(call rtk-outputs,Pl0): pl0.pg

$(GEN)/%.hs: $(GEN)/%.x
	cd $(ROOT) && cabal exec alex -- -g $(HERE)/$< -o $(HERE)/$@

$(GEN)/%.hs: $(GEN)/%.y
	cd $(ROOT) && cabal exec happy -- $(HERE)/$< --ghc -i$(HERE)/$(GEN)/$*.info -o $(HERE)/$@

pl0: Main.hs $(GENERATED)
	cd $(ROOT) && cabal exec -- ghc --make $(HERE)/Main.hs -i$(HERE) -i$(HERE)/$(GEN) -outputdir $(HERE)/build/pl0 -o $(HERE)/pl0

test-qq: TestQQ.hs $(GENERATED)
	cd $(ROOT) && cabal exec -- ghc --make $(HERE)/TestQQ.hs -i$(HERE) -i$(HERE)/$(GEN) -outputdir $(HERE)/build/test-qq -o $(HERE)/test-qq

test: build
	./test-qq
	./run_tests.sh

clean:
	rm -rf $(GEN) build pl0 test-qq
