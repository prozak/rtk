# Shared by the root and tutorial makefiles. ROOT and HERE point from
# the caller to the project root and back. GEN is local to the caller.
RTK_INPUTS := $(ROOT)/rtk.mk $(ROOT)/rtk.cabal \
    $(wildcard $(addprefix $(ROOT)/,*.hs *.x *.y app/*.hs src/generated/*.hs \
                test/golden/grammar/*.hs test/golden/grammar/*.x test/golden/grammar/*.y \
                test/golden/haskell/*.hs test/golden/haskell/*.x test/golden/haskell/*.y))

# Let Cabal check the executable once per invocation. Only changes to its
# inputs or to the grammar should invalidate the generated files.
.PHONY: build-rtk
build-rtk:
	cd $(ROOT) && cabal build

$(GEN):
	mkdir -p $@

# Callers supply the .pg prerequisite for each module prefix. A multi-target
# pattern rule groups all three outputs even on Make versions before 4.3.
rtk-outputs = $(addprefix $(GEN)/$(1),Lexer.x Parser.y QQ.hs)
$(call rtk-outputs,%): $(RTK_INPUTS) | build-rtk $(GEN)
	cd $(ROOT) && cabal exec rtk -- $(HERE)/$(filter %.pg,$^) $(HERE)/$(GEN)
