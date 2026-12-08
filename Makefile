SCHEME ?= scheme
CAP ?=
TEST_DIR ?= ../chez-test
BASE64_DIR ?= ../chez-base64
URL_DIR ?= ../chez-url
PYTHON ?= python3
OBJ := build/obj
DEPENDENCIES := $(BASE64_DIR)/build/obj/src:$(URL_DIR)/build/o2/src:$(TEST_DIR)/build/obj/src
LIBDIRS := src::$(OBJ)/src:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: deps build test differential bench clean $(TESTS:%=run/%)

deps:
	$(MAKE) -C $(TEST_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' build
	$(MAKE) -C $(BASE64_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' TEST_DIR=$(abspath $(TEST_DIR)) build
	$(MAKE) -C $(URL_DIR) SCHEME=$(SCHEME) CAP='$(CAP)' TEST_DIR=$(abspath $(TEST_DIR)) LEVEL=2 build

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs $(DEPENDENCIES) --script build.ss

# chez-test reports a failure on standard error and still exits 0, so a test
# file that writes there fails.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

differential: build
	$(CAP) $(PYTHON) tests/differential/run.py '$(SCHEME)' '$(LIBDIRS)'

# Level 3 removes Chez's safety checks, so its figures show what they cost.
bench:
	$(CAP) $(SCHEME) -q --script bench/bench.ss 2 $(BASE64_DIR)/src $(URL_DIR)/src
	$(CAP) $(SCHEME) -q --script bench/bench.ss 3 $(BASE64_DIR)/src $(URL_DIR)/src

clean:
	rm -rf build
