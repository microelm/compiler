SHELL := bash
.ONESHELL:
.SHELLFLAGS := -eu -o pipefail -c
.DELETE_ON_ERROR:
.DEFAULT_GOAL := build

ELM ?= elm
BUILD_DIR ?= ./build.nosync
SRC ?= ./src
PORT ?= 8888

SRCS := $(shell find $(SRC)/MicroElm -name 'V*.elm')
OBJS := ${subst $(SRC), $(BUILD_DIR), $(SRCS:.elm=.html)}
SCRIPTS := ${subst $(SRC), $(BUILD_DIR), $(shell find $(SRC)/script -name '*.css' -or -name '*.js')}
EXAMPLES := ${subst $(SRC), $(BUILD_DIR), $(shell find $(SRC)/examples -name '*.json'  -or -name '*.txt')}
CORE_FILES := $(addprefix $(BUILD_DIR)/core/, Prelude.elm List.elm Maybe.elm Result.elm)
PEG_SRCS := $(shell find deps/elm-peg/src -name '*.elm')
WORKBENCH_SRCS := $(addprefix $(SRC)/MicroElm/, Workbench.elm Compiler.elm Parser.elm Bindings.elm CustomRuntime.elm Kind.elm Patterns.elm) \
	$(SRC)/Wasm/Core.elm $(wildcard $(SRC)/Wasm/Core/*.elm) $(PEG_SRCS) elm.json

run: build
	@python3 -m http.server $(PORT) --bind 127.0.0.1 --directory "$(BUILD_DIR)"

reactor:
	@cd $(SRC)
	@$(ELM) reactor --port=$(PORT)

build: $(OBJS) $(SCRIPTS) $(EXAMPLES) $(CORE_FILES) $(BUILD_DIR)/MicroElm/Workbench.js $(BUILD_DIR)/playground.html $(BUILD_DIR)/index.html
	@echo Done

$(BUILD_DIR)/index.html: $(SRC)/workbench.html
	@$(MKDIR_P) -p $(@D)
	$(CP) $< $@

$(BUILD_DIR)/MicroElm/Workbench.js: $(WORKBENCH_SRCS)
	@$(MKDIR_P) -p $(@D)
	$(ELM) make $< --optimize --output=$@

$(BUILD_DIR)/%: $(SRC)/%
	@$(MKDIR_P) -p $(@D)
	$(CP) $< $@

$(BUILD_DIR)/MicroElm/%.js: $(SRC)/MicroElm/%.elm
	@#$(ELM) make $< --optimize --output=$@
	$(ELM) make $< --output=$@
$(BUILD_DIR)/MicroElm/%.html: $(SRC)/MicroElm/%.elm $(PEG_SRCS)
	@#$(ELM) make $< --optimize --output=$@
	$(ELM) make $< --output=$@


test-wasm:
	@tmp=$$(mktemp -d)
	trap 'rm -rf "$$tmp"' EXIT
	$(ELM) make tests/wasm/Smoke.elm --optimize --output="$$tmp/smoke.js"
	node --experimental-wasm-exnref tests/wasm/smoke.cjs "$$tmp/smoke.js"

test-compiler:
	@tmp=$$(mktemp -d)
	trap 'rm -rf "$$tmp"' EXIT
	$(ELM) make $(SRC)/MicroElm/Workbench.elm tests/compiler/PegChecks.elm --optimize --output="$$tmp/compiler.js"
	node tests/compiler/compiler.cjs "$$tmp/compiler.js"
	node tests/compiler/highlight.mjs

clean:
	@rm -rf elm-stuff
	rm -rf $(BUILD_DIR)

.PHONY: clean run reactor build test-wasm test-compiler

MKDIR_P ?= mkdir -p
CP ?= cp -f
