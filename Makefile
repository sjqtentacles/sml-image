# sml-image build
#
#   make            build the test binary with MLton (default)
#   make test       build + run tests under MLton
#   make test-poly  run tests under Poly/ML (use-and-run; no link step)
#   make all-tests  run the suite under both compilers
#   make fixtures   regenerate test/fixtures_png.sml and test/fixtures_bmp.sml
#                   (python3 + Pillow; test/fixtures.sml has no generator here)
#   make clean      remove build artifacts
#
# Layout B (dependent): own sources live in src/; sml-inflate and sml-color are
# vendored under lib/ and loaded first, in dependency order.

MLTON      ?= mlton
POLY       ?= poly
BIN        := bin
INFLATEDIR := lib/github.com/sjqtentacles/sml-inflate
COLORDIR   := lib/github.com/sjqtentacles/sml-color
TEST_MLB   := test/test.mlb
SRCS       := $(wildcard $(INFLATEDIR)/* $(COLORDIR)/* src/* test/*.sml) $(TEST_MLB)

.PHONY: all test poly test-poly verify-identical all-tests example fixtures clean example-poly

all: $(BIN)/test-mlton

$(BIN)/test-mlton: $(SRCS) | $(BIN)
	$(MLTON) -output $@ $(TEST_MLB)

# Build + run the demo, rendering the deterministic assets/demo.png shown in the
# README. Output is byte-identical across MLton and Poly/ML.
example: $(BIN)/demo
	mkdir -p assets
	./$(BIN)/demo

$(BIN)/demo: $(SRCS) examples/demo.sml examples/sources.mlb | $(BIN)
	$(MLTON) -output $@ examples/sources.mlb

test: $(BIN)/test-mlton
	$(BIN)/test-mlton

# Poly/ML has no native .mlb support; the suite runs at top level and exits on
# its own. Load vendored deps first (inflate, then color), then image, then the
# test driver.
poly test-poly:
	printf 'use "$(INFLATEDIR)/inflate.sig";\nuse "$(INFLATEDIR)/inflate.sml";\nuse "$(COLORDIR)/color.sig";\nuse "$(COLORDIR)/color.sml";\nuse "src/image.sig";\nuse "src/image.sml";\nuse "test/harness.sml";\nuse "test/fixtures.sml";\nuse "test/fixtures_png.sml";\nuse "test/fixtures_bmp.sml";\nuse "test/support.sml";\nuse "test/test_ppm.sml";\nuse "test/test_bmp_tga.sml";\nuse "test/test_png.sml";\nuse "test/test_roundtrip.sml";\nuse "test/test_edge.sml";\nuse "test/test_pixels.sml";\nuse "test/test_png_more.sml";\nuse "test/test_png_suite.sml";\nuse "test/test_bmp_more.sml";\nuse "test/test_props.sml";\nuse "test/entry.sml";\nuse "test/main.sml";\n' | $(POLY) -q --error-exit

all-tests: test test-poly verify-identical

# Demos are top-level scripts; run them under Poly/ML via use-loading.
example-poly:
	sh tools/polybuild -r examples/sources.mlb

fixtures:
	python3 -I tools/gen_png_fixtures.py > test/fixtures_png.sml
	python3 -I tools/gen_bmp_fixtures.py > test/fixtures_bmp.sml

$(BIN):
	mkdir -p $(BIN)

clean:
	rm -f $(BIN)/test-mlton

# The dual-compiler contract: both suites must print byte-identical output.
# Recursive make -s captures the raw suite stdout regardless of poly strategy.
verify-identical:
	$(MAKE) -s test > $(BIN)/out-mlton.txt
	$(MAKE) -s test-poly > $(BIN)/out-poly.txt
	diff $(BIN)/out-mlton.txt $(BIN)/out-poly.txt
	@echo "byte-identical: OK"
