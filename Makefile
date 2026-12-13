SHELL := bash
.ONESHELL:
.SHELLFLAGS := -eu -o pipefail -c
.DELETE_ON_ERROR:
.DEFAULT_GOAL := build

ELM ?= elm
BUILD_DIR ?= ./build.nosync
SRC ?= ./src
PORT ?= 8888
DOCS_PORT ?= 8080
CURL ?= curl
WIKI_VERSION := v1.8.0
WIKI_REPOSITORY := https://github.com/justgook/wiki
WIKI_MAKEFILE := $(BUILD_DIR)/wiki-$(WIKI_VERSION).mk
WIKI_ENGINE := $(abspath $(BUILD_DIR)/wiki-$(WIKI_VERSION))

SCRIPTS := $(patsubst $(SRC)/%,$(BUILD_DIR)/%,$(wildcard $(SRC)/script/playground/*.js $(SRC)/script/playground/*.css))
EXAMPLES := $(patsubst $(SRC)/%,$(BUILD_DIR)/%,$(wildcard $(SRC)/examples/workbench/*.txt))
CORE_FILES := $(addprefix $(BUILD_DIR)/core/, Prelude.elm Basics.elm Bitwise.elm Char.elm Elm/JsArray.elm List.elm Maybe.elm Result.elm Set.elm String.elm Tuple.elm Bytes.elm Bytes/Encode.elm Bytes/Decode.elm LICENSE.elm-core LICENSE.elm-bytes)
PEG_SRCS := $(shell find deps/elm-peg/src -name '*.elm')
WORKBENCH_SRCS := $(addprefix $(SRC)/MicroElm/, Workbench.elm Compiler.elm Parser.elm Bindings.elm ByteRuntime.elm CustomRuntime.elm Decimal.elm FloatText.elm Trigonometry.elm Infer.elm Kind.elm Patterns.elm) \
	$(SRC)/Wasm/Core.elm $(wildcard $(SRC)/Wasm/Core/*.elm) $(PEG_SRCS) elm.json

$(WIKI_MAKEFILE):
	@mkdir -p "$(@D)"
	trap 'rm -f "$@.tmp"' EXIT
	$(CURL) -fsSL --retry 3 "$(WIKI_REPOSITORY)/raw/$(WIKI_VERSION)/Makefile" -o "$@.tmp"
	mv "$@.tmp" "$@"

.PHONY: doc-assets
doc-assets: docs/compatibility.md

docs/compatibility.md: tools/compatibility-report.cjs tests/compat/milestones.cjs tests/compat/elm.json tools/workbench.cjs $(wildcard $(SRC)/core/*.elm $(SRC)/core/*/*.elm) $(BUILD_DIR)/MicroElm/Workbench.js
	@trap 'rm -f "$@.tmp"' EXIT
	ELM="$(ELM)" node $< "$(BUILD_DIR)/MicroElm/Workbench.js" > "$@.tmp"
	mv "$@.tmp" "$@"

.PHONY: docs serve-docs validate-docs
docs serve-docs validate-docs: $(WIKI_MAKEFILE)
	$(MAKE) -f "$<" "$(if $(filter docs,$@),build,$(patsubst %-docs,%,$@))" \
		WIKI_REPOSITORY="$(WIKI_REPOSITORY)" WIKI_VERSION="$(WIKI_VERSION)" WIKI_ENGINE="$(WIKI_ENGINE)" \
		WIKI_SOURCE="$(abspath docs)" WIKI_OUTPUT="$(abspath $(BUILD_DIR)/docs)" PORT="$(DOCS_PORT)"

run: build
	@python3 -m http.server $(PORT) --bind 127.0.0.1 --directory "$(BUILD_DIR)"

build: $(SCRIPTS) $(EXAMPLES) $(CORE_FILES) $(BUILD_DIR)/MicroElm/Workbench.js $(BUILD_DIR)/index.html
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

self-host: $(BUILD_DIR)/MicroElm/Workbench.js
	node tools/self-host.cjs $(BUILD_DIR)/MicroElm/Workbench.js

test-compat: $(BUILD_DIR)/MicroElm/Workbench.js
	ELM="$(ELM)" node tests/compat/compare.cjs $<

test-wasm:
	@tmp=$$(mktemp -d)
	trap 'rm -rf "$$tmp"' EXIT
	$(ELM) make tests/wasm/Smoke.elm --optimize --output="$$tmp/smoke.js"
	node --experimental-wasm-exnref tests/wasm/smoke.cjs "$$tmp/smoke.js"

test-compiler:
	@tmp=$$(mktemp -d)
	trap 'rm -rf "$$tmp"' EXIT
	$(ELM) make $(SRC)/MicroElm/Workbench.elm tests/compiler/PegChecks.elm tests/compiler/BootstrapChecks.elm --optimize --output="$$tmp/compiler.js"
	node tests/compiler/compiler.cjs "$$tmp/compiler.js"
	node tests/compiler/highlight.mjs

clean:
	@rm -rf elm-stuff
	rm -rf $(BUILD_DIR)

.PHONY: clean run build self-host test-wasm test-compiler test-compat

MKDIR_P ?= mkdir -p
CP ?= cp -f
