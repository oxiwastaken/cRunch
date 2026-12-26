MLTON  ?= mlton
PYTHON ?= python3

BUILD  := build
ENGINE := $(BUILD)/crunch
TESTS  := $(BUILD)/engine-tests
VENV   := .venv
VENV_PY := $(VENV)/bin/python

SRC      := $(wildcard engine/src/*.sml engine/src/*.mlb)
TEST_SRC := $(wildcard engine/tests/*.sml engine/tests/*.mlb)

.PHONY: check build test test-engine test-tools venv clean
.DELETE_ON_ERROR:

check: build test

build: $(ENGINE) $(TESTS)

test: test-engine test-tools

test-engine: $(TESTS)
	./$(TESTS)

test-tools: $(ENGINE) $(VENV)/.ready
	$(VENV_PY) -m unittest discover -s tools/tests -t tools

venv: $(VENV)/.ready

$(ENGINE): $(SRC)
	@mkdir -p $(@D)
	$(MLTON) -output $@ engine/src/main.mlb

$(TESTS): $(SRC) $(TEST_SRC)
	@mkdir -p $(@D)
	$(MLTON) -output $@ engine/tests/tests.mlb

# Installing pip is slow, so skip it until a package is needed.
$(VENV)/.ready: tools/requirements.txt
	if grep -q '^[^#]' $<; then \
	  $(PYTHON) -m venv $(VENV) && $(VENV_PY) -m pip install -r $<; \
	else \
	  $(PYTHON) -m venv --without-pip $(VENV); \
	fi
	touch $@

clean:
	rm -rf $(BUILD) $(VENV)
