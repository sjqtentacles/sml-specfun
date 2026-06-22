# sml-specfun build
#
#   make            build the test binary with MLton (default)
#   make test       build + run tests under MLton
#   make test-poly  run tests under Poly/ML (use-and-run; no link step)
#   make all-tests  run the suite under both compilers
#   make example    run examples/demo.sml (deterministic value table)
#   make clean      remove build artifacts
#
# Layout A: the library sources live directly under
# lib/github.com/sjqtentacles/sml-specfun/ and are basis-library only -- no
# vendored dependencies.

MLTON      ?= mlton
POLY       ?= poly
BIN        := bin
LIBDIR     := lib/github.com/sjqtentacles/sml-specfun
TEST_MLB   := test/sources.mlb
SRCS       := $(wildcard $(LIBDIR)/*.sig $(LIBDIR)/*.sml) $(LIBDIR)/sources.mlb \
              $(wildcard test/*.sml) $(TEST_MLB)

.PHONY: all test poly test-poly all-tests example clean

all: $(BIN)/test-mlton

$(BIN)/test-mlton: $(SRCS) | $(BIN)
	$(MLTON) -output $@ $(TEST_MLB)

test: $(BIN)/test-mlton
	$(BIN)/test-mlton

# Poly/ML has no native .mlb support; the suite runs at top level and exits on
# its own.  The library is basis-only, so we just load the specfun sources,
# then the harness/helpers, then the test driver, in dependency order.
poly test-poly:
	printf 'use "$(LIBDIR)/specfun.sig";\nuse "$(LIBDIR)/specfun.sml";\nuse "test/harness.sml";\nuse "test/support.sml";\nuse "test/test_gamma.sml";\nuse "test/test_erf.sml";\nuse "test/test_incomplete.sml";\nuse "test/entry.sml";\nuse "test/main.sml";\n' | $(POLY) -q --error-exit

all-tests: test test-poly

example: $(BIN)/demo
	./$(BIN)/demo

$(BIN)/demo: $(SRCS) examples/demo.sml examples/sources.mlb | $(BIN)
	$(MLTON) -output $@ examples/sources.mlb

$(BIN):
	mkdir -p $(BIN)

clean:
	rm -f $(BIN)/test-mlton $(BIN)/demo
