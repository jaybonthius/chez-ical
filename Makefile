SCHEME ?= scheme
CAP ?=
DATETIME_DIR ?= ../chez-datetime
TEST_DIR ?= ../chez-test
LEVEL ?= 2
OBJ := build/o$(LEVEL)
# The dependencies are compiled into this tree, so their checkouts are not written to.
DEPENDENCIES := $(DATETIME_DIR)/src::$(OBJ)/datetime:$(TEST_DIR)/src::$(OBJ)/chez-test
LIBDIRS := src::$(OBJ)/src:tests::$(OBJ)/tests:$(DEPENDENCIES)
TESTS := $(sort $(wildcard tests/*-test.sps))

.PHONY: build test differential bench clean $(TESTS:%=run/%)

# Phony so that Chez, which tracks what each object was built against,
# decides what is stale.
build:
	$(CAP) $(SCHEME) -q --libdirs '$(DEPENDENCIES)' --script build.ss $(LEVEL) $(OBJ)

# chez-test reports a failure on standard error and still exits 0, so a test
# file that writes there fails.
test: $(TESTS:%=run/%)

$(TESTS:%=run/%): run/%: build
	@err=$$(mktemp); \
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program ./$(OBJ)/$(*:.sps=.so) 2> $$err; \
	status=$$?; cat $$err >&2; \
	if [ $$status -ne 0 ] || [ -s $$err ]; then rm -f $$err; echo "FAIL $*" >&2; exit 1; fi; \
	rm -f $$err

# Needs an Emacs of 30 or later, libical, and a Python with icalendar,
# python-dateutil and recurring-ical-events. EMACS_LISP is the lisp/calendar
# directory of Emacs 31 or later, whose iCalendar files the Emacs loads.
PYTHON ?= python3
EMACS ?= emacs
EMACS_LISP ?=
LIBICAL ?= libical.so.3
# A Python that can load LIBICAL; it needs nothing else.
LIBICAL_PYTHON ?= /usr/bin/python3
CASES ?= 4000
SEED ?= 1

differential: build
	mkdir -p build/differential
	$(CAP) $(PYTHON) tests/differential/test_classify.py
	$(CAP) $(PYTHON) tests/differential/run.py --scheme '$(SCHEME)' --libdirs '$(LIBDIRS)' \
	  --emacs '$(EMACS)' --emacs-lisp '$(EMACS_LISP)' --libical '$(LIBICAL)' --libical-python '$(LIBICAL_PYTHON)' \
	  --cases $(CASES) --seed $(SEED) --work build/differential

bench: build
	$(CAP) $(SCHEME) --libdirs '$(LIBDIRS)' --program bench/bench.sps

clean:
	rm -rf build
