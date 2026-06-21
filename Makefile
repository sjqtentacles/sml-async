# sml-async build
#
#   make            build the test binary with MLton (default)
#   make test       build + run tests under MLton
#   make poly       build the test binary with Poly/ML
#   make test-poly  build + run tests under Poly/ML
#   make all-tests  run the suite under both compilers
#   make example    build + run the examples/demo (MLton)
#   make example-poly  build + run the examples/demo (Poly/ML)
#   make clean      remove build artifacts

MLTON      ?= mlton
BIN        := bin
LIBDIR     := lib/github.com/sjqtentacles/sml-async
TEST_MLB   := test/sources.mlb
EX_MLB     := examples/sources.mlb
SRCS       := $(wildcard $(LIBDIR)/*.sml $(LIBDIR)/*.sig) $(wildcard test/*.sml) $(TEST_MLB) $(LIBDIR)/sources.mlb
EX_SRCS    := $(wildcard $(LIBDIR)/*.sml $(LIBDIR)/*.sig) $(wildcard examples/*.sml) $(EX_MLB) $(LIBDIR)/sources.mlb

.PHONY: all test poly test-poly all-tests example example-poly clean

all: $(BIN)/test-mlton

$(BIN)/test-mlton: $(SRCS) | $(BIN)
	$(MLTON) -output $@ $(TEST_MLB)

test: $(BIN)/test-mlton
	$(BIN)/test-mlton

poly: $(BIN)/test-poly

$(BIN)/test-poly: $(SRCS) tools/polybuild | $(BIN)
	sh tools/polybuild -o $@ $(TEST_MLB)

test-poly: $(BIN)/test-poly
	$(BIN)/test-poly

all-tests: test test-poly

example: $(BIN)/example-mlton
	$(BIN)/example-mlton

$(BIN)/example-mlton: $(EX_SRCS) | $(BIN)
	$(MLTON) -output $@ $(EX_MLB)

example-poly: $(BIN)/example-poly
	$(BIN)/example-poly

$(BIN)/example-poly: $(EX_SRCS) tools/polybuild | $(BIN)
	sh tools/polybuild -o $@ $(EX_MLB)

$(BIN):
	mkdir -p $(BIN)

clean:
	rm -rf $(BIN)
