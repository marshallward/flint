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
ARCHIVE_TESTS = frontend declarations expressions project lifecycle edits consumers recognition fixed inquiry effects completeness
ARCHIVE_BINS = $(addprefix $(OUT)/test_,$(ARCHIVE_TESTS))
MOM6 = samples/mom6
MAX_MS ?= 100
export OMP_NUM_THREADS ?= 6
export OMP_DYNAMIC = FALSE

.PHONY: all cli frontend scanner install uninstall clean mom6 mom6-docs benchmark FORCE
.PHONY: check check-native check-python check-integration check-all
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

FRONTEND_SOURCES = bulk.f90 conditions.f90 macro_records.f90 source_input.f90 directive_text.f90 source_selection.f90 preprocess.f90 \
                   declarations.f90 flint_lexical.f90 flint_statements.f90 program_units.f90 statement_heads.f90 \
                   intrinsic_catalog.f90 syntax.f90 semantic_views.f90 macro_definitions.f90 expansion.f90 \
                   expressions.f90 array_specs.f90 type_selectors.f90 procedure_headers.f90 intrinsic_modules.f90 association_syntax.f90 \
                   flint_roles.f90 token_syntax.f90 action_syntax.f90 specification_syntax.f90 control_syntax.f90 \
                   io_syntax.f90 image_syntax.f90 attribute_objects.f90 \
                   declared_types.f90 binding_maps.f90 kind_queries.f90 procedure_interfaces.f90 symbols.f90 continuations.f90 fixed.f90 frontend.f90 \
                   concurrent.f90 coarrays.f90 array_characteristics.f90 integer_values.f90 bound_expressions.f90 \
                   array_values.f90 interface_reader.f90 \
                   formats.f90 region_model.f90 declaration_regions.f90 regions.f90 flint_processor.f90 type_facts.f90 expression_bindings.f90 \
                   expression_results.f90 argument_association.f90 argument_reasons.f90 intrinsic_arguments.f90 \
                   argument_checks.f90 procedure_checks.f90 procedure_resolution.f90 intrinsic_checks.f90 intrinsic_types.f90 \
                   expression_types.f90 access.f90 local_lifetimes.f90 flint_effects.f90 storage_association.f90 \
                   intrinsic_actions.f90 scope_syntax.f90 \
                   header_syntax.f90 form_model.f90 \
                   execution_forms.f90 statement_forms.f90 attribute_inquiries.f90 implicit_typing.f90 requirements.f90 \
                   project_names.f90 storage_layouts.f90 project_model.f90 project_summary.f90 project_resolution.f90 \
                   project_link.f90 project_reader.f90 project.f90 \
                   inclusion.f90 edits.f90 diff.f90 statistics.f90 flint_source.f90 \
                   format_rules.f90 format.f90 diagnostics.f90 line_checks.f90 documentation.f90 \
                   flint_analysis.f90 flint_semantics.f90 assignments.f90 statement_effects.f90 flint_flow.f90 \
                   feature_catalog.f90 flint_standards.f90 call_graph.f90 flint_project.f90 flint_macros.f90
FRONTEND_OBJECTS = $(addprefix $(OUT)/,$(FRONTEND_SOURCES:.f90=.o))
CLI_SOURCES = termination.f90 graphs.f90 paths.f90 json_output.f90 grammar_output.f90 source_output.f90 cli_help.f90 \
              tag_reports.f90 tag.f90 doc_checks.f90 index_output.f90 rst.f90 format_output.f90 \
              cli_arguments.f90 cli_completion.f90 config.f90 navigation.f90 macros.f90 cli_options.f90 cli.f90 main.f90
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
	$(PYTHON) tools/make_dependencies.py $(DEP_FLINT) $(OUT) $(if $(filter check-dependencies,$@),--check)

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

$(FRONTEND): $(FRONTEND_OBJECTS)
	$(RM) $@
	$(AR) rcs $@ $^

$(CLI): $(CLI_OBJECTS) $(C_OBJECTS) $(FRONTEND)
	$(FC) -O3 $(OMP_FLAG) $(FFLAGS) $^ -o $@

$(OUT)/test_liminals: src/lexical/bulk.f90 src/lexical/states.inc tests/liminals.f90 Makefile
	mkdir -p $(OUT)/tests
	$(FC) -g $(CHECK_FLAGS) $(call module_dir,$(OUT)/tests) $< tests/liminals.f90 -o $@

$(OUT)/docstrings $(OUT)/dependencies $(OUT)/index_case: $(OUT)/%: examples/%.f90 $(FRONTEND)
	$(FC) $(OMP_FLAG) $(FFLAGS) -I$(OUT) $^ -o $@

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
