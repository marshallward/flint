# GNU Make supplies f77 as a built-in default. Respect explicit compiler
# selections from the environment as well as the command line.
ifeq ($(origin FC),default)
FC = gfortran
endif
FC ?= gfortran
export FC FFLAGS CC CPPFLAGS CFLAGS
ifneq ($(filter ifx,$(notdir $(FC))),)
OMP_FLAG = -qopenmp
CHECK_FLAGS = -check bounds,pointers
RECURSIVE_FLAG = -recursive
module_dir = -module $(1) -I$(1)
else
OMP_FLAG = -fopenmp
CHECK_FLAGS = -fcheck=all
RECURSIVE_FLAG = -frecursive
module_dir = -J$(1)
endif

PREFIX ?= $(HOME)/.local
BINDIR ?= $(PREFIX)/bin
DATADIR ?= $(PREFIX)/share
BASH_COMPLETION = $(DATADIR)/bash-completion/completions/flint
ZSH_COMPLETION = $(DATADIR)/zsh/site-functions/_flint
FISH_COMPLETION = $(DATADIR)/fish/vendor_completions.d/flint.fish
TCSH_COMPLETION = $(DATADIR)/tcsh/completions/flint.tcsh
# Source archives carry the same base version as checkouts.
BASE_VERSION := $(shell cat VERSION)
ifneq ($(findstring -dev,$(BASE_VERSION)),)
REVISION := $(shell test -e .git && git describe --always --dirty --match '' 2>/dev/null)
endif
VERSION ?= $(BASE_VERSION)$(if $(REVISION),+$(REVISION))
PYTHON ?= python3
OUT = build
CLI = $(OUT)/flint
LIB = $(OUT)/libflint_scan.so
FRONTEND = $(OUT)/libflint_frontend.a
ARCHIVE_TESTS = frontend declarations expressions project lifecycle edits consumers recognition fixed inquiry effects completeness cfg
ARCHIVE_BINS = $(addprefix $(OUT)/test_,$(ARCHIVE_TESTS))
MOM6 = samples/mom6
MAX_MS ?= 100
export OMP_NUM_THREADS ?= 6
export OMP_DYNAMIC = FALSE

.PHONY: all cli frontend scanner install uninstall clean mom6 mom6-docs benchmark FORCE
.PHONY: check check-native check-python check-integration check-all check-hlfir
all: $(CLI)
cli: $(CLI)
scanner: $(LIB)
frontend: $(FRONTEND)

install: $(CLI)
	install -d "$(DESTDIR)$(BINDIR)"
	install -m 755 $(CLI) "$(DESTDIR)$(BINDIR)/flint"
	install -d "$(DESTDIR)$(dir $(BASH_COMPLETION))" "$(DESTDIR)$(dir $(ZSH_COMPLETION))" \
	           "$(DESTDIR)$(dir $(FISH_COMPLETION))" "$(DESTDIR)$(dir $(TCSH_COMPLETION))"
	install -m 644 completions/flint.bash "$(DESTDIR)$(BASH_COMPLETION)"
	install -m 644 completions/_flint "$(DESTDIR)$(ZSH_COMPLETION)"
	install -m 644 completions/flint.fish "$(DESTDIR)$(FISH_COMPLETION)"
	install -m 644 completions/flint.tcsh "$(DESTDIR)$(TCSH_COMPLETION)"

uninstall:
	rm -f "$(DESTDIR)$(BINDIR)/flint"
	rm -f "$(DESTDIR)$(BASH_COMPLETION)" "$(DESTDIR)$(ZSH_COMPLETION)" \
	      "$(DESTDIR)$(FISH_COMPLETION)" "$(DESTDIR)$(TCSH_COMPLETION)"

$(LIB): src/lexical/bulk.f90 src/lexical/states.inc Makefile
	mkdir -p $(OUT)/shared
	$(FC) -O3 $(RECURSIVE_FLAG) -fPIC -shared $(call module_dir,$(OUT)/shared) $< -o $@

# The CLI owns rendering, platform integration and documentation commands.
# Documentation extraction itself is part of the frontend library.
CLI_SOURCES := $(notdir $(wildcard src/cli/*.f90 src/output/*.f90 src/platform/*.f90)) \
               main.f90 doc_checks.f90 rst.f90
FORTRAN_SOURCES := $(notdir $(wildcard src/*.f90 src/*/*.f90))
FRONTEND_SOURCES := $(filter-out $(CLI_SOURCES),$(FORTRAN_SOURCES))
FRONTEND_OBJECTS = $(addprefix $(OUT)/,$(FRONTEND_SOURCES:.f90=.o))
CLI_OBJECTS = $(addprefix $(OUT)/,$(CLI_SOURCES:.f90=.o))
# paths.c and paths.f90 both contribute to the executable.
C_OBJECTS = $(OUT)/paths_c.o $(OUT)/replace_c.o

# .mod files and objects belong to one toolchain. Check capabilities on
# a clean build or compiler change, without executing the target binary.
$(FRONTEND_OBJECTS) $(CLI_OBJECTS) $(C_OBJECTS) $(LIB) $(OUT)/test_liminals: $(OUT)/toolchain
$(OUT)/toolchain: FORCE Makefile
	@mkdir -p $(OUT)
	@printf '%s\n' "$$FC" "$$FFLAGS" "$$CC" "$$CPPFLAGS" "$$CFLAGS" > $@.tmp
	@$(FC) --version >> $@.tmp || { echo "Set FC to gfortran or ifx." >&2; exit 1; }
	@$(CC) --version >> $@.tmp || { echo "Set CC to a C compiler." >&2; exit 1; }
	@if cmp -s $@.tmp $@; then rm -f $@.tmp; else \
	  printf '%s\n' 'program probe' 'use omp_lib' \
	    'if (omp_get_max_threads() < 1) stop 1' 'end program' > $@.f90; \
	  $(FC) $(OMP_FLAG) $(FFLAGS) $@.f90 -o $@.probe || { \
	    rm -f $@.f90 $@.probe $@.tmp; \
	    echo "Flint requires a Fortran compiler with OpenMP. Use gfortran or ifx." >&2; \
	    exit 1; }; \
	  rm -f $@.f90 $@.probe; mv $@.tmp $@; \
	fi

clean:
	$(RM) $(FRONTEND_OBJECTS) $(CLI_OBJECTS) $(C_OBJECTS) $(OUT)/replace.o $(OUT)/*.mod $(OUT)/*.smod
	$(RM) $(FRONTEND) $(ARCHIVE_BINS) $(OUT)/test_analysis
	$(RM) $(CLI) $(LIB) $(OUT)/test_liminals $(OUT)/shared/bulk_scanner.mod $(OUT)/tests/bulk_scanner.mod
	$(RM) $(OUT)/version.inc $(OUT)/version.inc.tmp $(OUT)/explanations.inc
	$(RM) $(OUT)/toolchain $(OUT)/toolchain.tmp $(OUT)/toolchain.f90 $(OUT)/toolchain.probe
	$(RM) $(OUT)/members $(OUT)/members.tmp
	$(RM) $(OUT)/self-assignments.jsonl $(OUT)/source-graph.dot
	$(RM) $(OUT)/source-views/index.html $(OUT)/source-views/*.svg

$(OUT)/%_c.o: src/platform/%.c Makefile
	mkdir -p $(OUT)
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

# Keep object names flat; Fortran source basenames are unique across subsystems.
vpath %.f90 src $(wildcard src/*/)
$(OUT)/%.o: %.f90 Makefile
	mkdir -p $(OUT)
	$(FC) -O3 $(OMP_FLAG) $(FFLAGS) $(call module_dir,$(OUT)) -I$(OUT) -c $< -o $@

# A standalone refresh can use an existing binary even if the old rules
# are missing or prevent the current sources from compiling.
DEP_FLINT ?= $(CLI)
ifeq ($(MAKECMDGOALS),$(filter update-dependencies check-dependencies,$(MAKECMDGOALS)))
reuse_flint := $(and $(MAKECMDGOALS),$(wildcard $(DEP_FLINT)))
endif
ifeq ($(reuse_flint),)
include mk/dependencies.mk
update-dependencies check-dependencies: $(DEP_FLINT)
endif

.PHONY: update-dependencies check-dependencies
update-dependencies check-dependencies: $(OUT)/version.inc $(OUT)/explanations.inc
	@set -e; tmp="$(OUT)/dependencies.mk.$$$$"; trap 'rm -f "$$tmp"' EXIT; \
	  "$(DEP_FLINT)" dependencies --make --openmp --build-dir "$(OUT)" src/ > "$$tmp"; \
	  if cmp -s mk/dependencies.mk "$$tmp"; then exit 0; fi; \
	  if test "$@" = check-dependencies; then \
	    echo "Run make update-dependencies and commit the result." >&2; \
	    diff -u mk/dependencies.mk "$$tmp"; \
	  else \
	    mkdir -p mk; mv "$$tmp" mk/dependencies.mk; \
	  fi

$(OUT)/version.inc: FORCE
	mkdir -p $(OUT)
	@echo "character(*), parameter :: version = '$(VERSION)'" > $@.tmp
	@cmp -s $@.tmp $@ || cp $@.tmp $@
	@rm -f $@.tmp

# Embed the same plain-text rule pages shipped with the Python package.
$(OUT)/explanations.inc: data/explanations.txt Makefile
	mkdir -p $(OUT)
	awk '/^# / { print "case (\"" $$2 "\")"; blank=0; $$0=$$2 } \
	     /^$$/ { blank=1; next } \
	     { if (blank) print "print \047(a)\047, \"\""; blank=0; \
	       gsub(/"/,"\"\""); print "print \047(a)\047, \"" $$0 "\"" }' $< > $@

# Removing a source drops a prerequisite, which by itself does not make
# an existing archive stale. Track membership separately from object times.
$(OUT)/members: FORCE
	@mkdir -p $(OUT)
	@printf '%s\n' '$(FRONTEND_SOURCES)' '$(CLI_SOURCES)' > $@.tmp
	@if cmp -s $@.tmp $@; then rm -f $@.tmp; else mv $@.tmp $@; fi

$(FRONTEND): $(FRONTEND_OBJECTS) $(OUT)/members
	$(RM) $@
	$(AR) rcs $@ $(FRONTEND_OBJECTS)

$(CLI): $(CLI_OBJECTS) $(C_OBJECTS) $(FRONTEND)
	$(FC) -O3 $(OMP_FLAG) $(FFLAGS) $^ -o $@

$(OUT)/test_liminals: src/lexical/bulk.f90 src/lexical/states.inc tests/liminals.f90 Makefile
	mkdir -p $(OUT)/tests
	$(FC) -g $(CHECK_FLAGS) $(call module_dir,$(OUT)/tests) $< tests/liminals.f90 -o $@

$(OUT)/docstrings $(OUT)/dependencies $(OUT)/index_case $(OUT)/hlfir: $(OUT)/%: examples/%.f90 $(FRONTEND)
	$(FC) $(OMP_FLAG) $(FFLAGS) -I$(OUT) $^ -o $@

# Optional experiment: requires Flang and fir-opt 21.1.8.
check-hlfir: $(OUT)/hlfir
	$(PYTHON) tests/hlfir.py $<

$(ARCHIVE_BINS): $(OUT)/test_%: tests/%.f90 $(FRONTEND)
	$(FC) -g $(CHECK_FLAGS) $(OMP_FLAG) $(FFLAGS) -I$(OUT) $^ -o $@

$(OUT)/test_analysis: tests/analysis.f90 $(FRONTEND)
	$(FC) -g $(CHECK_FLAGS) $(OMP_FLAG) $(FFLAGS) $(call module_dir,$(OUT)) -I$(OUT) $^ -o $@

check: check-native
check-native: cli $(OUT)/test_liminals $(ARCHIVE_BINS) $(OUT)/test_analysis $(OUT)/docstrings $(OUT)/dependencies
	$(OUT)/test_liminals
	$(OUT)/test_recognition
	$(OUT)/test_fixed
	$(OUT)/test_inquiry
	$(OUT)/test_effects
	$(OUT)/test_cfg
	$(OUT)/test_completeness
	$(OUT)/test_analysis
	$(OUT)/dependencies tests/fixtures/geometry.F90
	$(OUT)/docstrings examples/docstrings.f90
	$(OUT)/docstrings --outline examples/docstrings.f90
	$(OUT)/test_frontend
	$(OUT)/test_declarations
	$(OUT)/test_expressions
	$(OUT)/test_project
	$(OUT)/test_lifecycle
	$(OUT)/test_edits
	$(OUT)/test_consumers
	$(CLI) index tests/fixtures

check-all: check check-integration check-python review-completeness

.PHONY: review-completeness
review-completeness: $(OUT)/test_completeness
	$(PYTHON) tools/completeness.py --probe $< $(REVIEW_FLAGS)

# Use Flint alongside MOM6 as a regression corpus: src/ exercises derived-type
# constructors, character handling, bit masks and recursive tree walks.
# 2026-12-26 development snapshot (--cpp --openmp): 31,865 statements;
# 6,383 valid, 0 invalid and 1,468 unknown ordinary assignments (81.3% valid).
# Unknown: dispatch 672, operand 416, destination 312, shape 59, rank 8,
# types 1. The 114 unchecked pointer assignments have separate rules.
# Investigate span(...) constructors and IOR in flint_flow::closure. Reduce
# uncertain sites to regression tests; compare locations as well as totals.
# These counts describe implemented checks only. Keep this informational:
# source edits change the denominators, and unknown is not a diagnosis.
.PHONY: self-analysis source-graph source-views
source-views: $(CLI)
	$(PYTHON) tools/source_views.py $(CLI)

source-graph: $(CLI)
	$(PYTHON) tools/source_graph.py $(CLI) $(FRONTEND_SOURCES)

self-analysis: source-graph
	$(PYTHON) tools/self_analysis.py $(CLI)

check-python:
	cd python && $(PYTHON) -m unittest discover -s tests

# Keep the Python source distribution self-contained even on systems
# that check out symbolic links as plain text.
check-integration: $(CLI) $(LIB) $(OUT)/index_case source-graph check-dependencies
	cmp data/explanations.txt python/flint/formatting/explanations.txt
	@for f in LICENSE NOTICE AUTHORS; do cmp $$f python/$$f || exit 1; done
	PYTHONPATH="$(CURDIR)/tools:$(CURDIR)/python" FLINT_NATIVE=$(abspath $(CLI)) \
	    FLINT_SCAN_LIBRARY=$(abspath $(LIB)) $(PYTHON) -m unittest discover -s tests/integration $(TEST_FLAGS)
	$(PYTHON) tools/bulk.py tests/fixtures --check
	$(PYTHON) tools/project.py tests/fixtures --verify --verify-cli $(CLI)
	$(PYTHON) tools/semantic_review.py --cli $(CLI)

mom6-docs: $(CLI)
	$(PYTHON) tools/verify_docs.py $(CLI) $(MOM6)

benchmark: benchmark-corpus
.PHONY: benchmark-corpus
benchmark-corpus: $(CLI)
	$(PYTHON) tools/corpus.py --cli $(CLI) $(CORPUS_FLAGS)

mom6: $(CLI)
	test -f $(MOM6)/config_src/memory/dynamic_symmetric/MOM_memory.h
	$(PYTHON) tools/bulk.py $(MOM6)/src --check
	$(PYTHON) tools/project.py $(MOM6)/src -I $(MOM6)/config_src/memory/dynamic_symmetric \
	    --mom6-baseline --max-ms $(MAX_MS) --verify-cli $(CLI)
