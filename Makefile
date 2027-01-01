MLTON  ?= mlton
PYTHON ?= python3

BUILD  := build
ENGINE := $(BUILD)/crunch
TESTS  := $(BUILD)/engine-tests
VENV   := .venv
VENV_PY := $(VENV)/bin/python

SRC      := $(wildcard engine/src/*.sml engine/src/*.mlb)
TEST_SRC := $(wildcard engine/tests/*.sml engine/tests/*.mlb)

# Tests get 2 GB of memory and a minute, so a runaway one cannot freeze the
# computer. The Python tests also set these limits themselves.
LIMIT := ulimit -v 2097152 && timeout 60

.PHONY: check build test test-engine test-tools test-slow test-time venv clean
.DELETE_ON_ERROR:

check: build test

build: $(ENGINE) $(TESTS)

test: test-engine test-tools

test-engine: $(TESTS)
	$(LIMIT) ./$(TESTS)

# Each file of tests on its own, several at once.
test-tools: $(ENGINE) $(VENV)/.ready
	@$(MAKE) --no-print-directory -j4 -Otarget \
	  $(patsubst tools/tests/%.py,run-%,$(wildcard tools/tests/test_*.py))

# Not part of check: larger boards, deeper counts and more simulations.
test-slow: $(ENGINE) $(VENV)/.ready
	@$(MAKE) --no-print-directory -j3 -Otarget \
	  $(patsubst tools/tests/%.py,run-%,$(wildcard tools/tests/slow_*.py))

run-%:
	$(LIMIT) $(VENV_PY) -m unittest discover -s tools/tests -t tools -p '$*.py'

# Not part of check: 500 games on the clock, with nothing else running.
GAMES ?= 500
test-time: $(ENGINE) $(VENV)/.ready
	ulimit -v 2097152 && cd tools && $(CURDIR)/$(VENV_PY) -m tests.time_engine $(GAMES)

venv: $(VENV)/.ready

$(ENGINE): $(SRC)
	@mkdir -p $(@D)
	$(MLTON) -codegen c -output $@ engine/src/main.mlb

$(TESTS): $(SRC) $(TEST_SRC)
	@mkdir -p $(@D)
	$(MLTON) -codegen c -output $@ engine/tests/tests.mlb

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
