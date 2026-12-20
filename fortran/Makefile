FC = gfortran
PREFIX ?= $(HOME)/.local
BINDIR ?= $(PREFIX)/bin
DATADIR ?= $(PREFIX)/share
BASH_COMPLETION = $(DATADIR)/bash-completion/completions/flint
ZSH_COMPLETION = $(DATADIR)/zsh/site-functions/_flint
FISH_COMPLETION = $(DATADIR)/fish/vendor_completions.d/flint.fish
TCSH_COMPLETION = $(DATADIR)/tcsh/completions/flint.tcsh
VERSION ?= $(shell git describe --tags --always --dirty 2>/dev/null || echo dev)
PYTHON ?= python3
OUT = ../build/fortran
CLI = $(OUT)/flint
LIB = $(OUT)/libflint_scan.so
MOM6 = ../samples/mom6
MAX_MS ?= 100
export OMP_NUM_THREADS ?= 6
export OMP_DYNAMIC = FALSE

.PHONY: all cli install uninstall check clean mom6 mom6-docs FORCE
all: $(CLI) $(LIB)
cli: $(CLI)

install: $(CLI)
	install -d "$(DESTDIR)$(BINDIR)"
	install -m 755 $(CLI) "$(DESTDIR)$(BINDIR)/flint"
	install -d "$(DESTDIR)$(dir $(BASH_COMPLETION))" "$(DESTDIR)$(dir $(ZSH_COMPLETION))" \
	           "$(DESTDIR)$(dir $(FISH_COMPLETION))" "$(DESTDIR)$(dir $(TCSH_COMPLETION))"
	install -m 644 ../completions/flint.bash "$(DESTDIR)$(BASH_COMPLETION)"
	install -m 644 ../completions/_flint "$(DESTDIR)$(ZSH_COMPLETION)"
	install -m 644 ../completions/flint.fish "$(DESTDIR)$(FISH_COMPLETION)"
	install -m 644 ../completions/flint.tcsh "$(DESTDIR)$(TCSH_COMPLETION)"

uninstall:
	rm -f "$(DESTDIR)$(BINDIR)/flint"
	rm -f "$(DESTDIR)$(BASH_COMPLETION)" "$(DESTDIR)$(ZSH_COMPLETION)" \
	      "$(DESTDIR)$(FISH_COMPLETION)" "$(DESTDIR)$(TCSH_COMPLETION)"

$(LIB): bulk.f90 states.inc Makefile
	mkdir -p $(OUT)/shared
	$(FC) -O3 -frecursive -fPIC -shared -J$(OUT)/shared bulk.f90 -o $@

SOURCES = bulk.f90 conditions.f90 preprocess.f90 expansion.f90 paths.f90 declarations.f90 syntax.f90 tag.f90 \
          symbols.f90 documentation.f90 project.f90 graphs.f90 rst.f90 edits.f90 format.f90 line_checks.f90 \
          config.f90 diagnostics.f90 statistics.f90 main.f90
F_OBJECTS = $(addprefix $(OUT)/,$(SOURCES:.f90=.o))
# paths.c and paths.f90 both contribute to the executable.
C_OBJECTS = $(OUT)/paths_c.o $(OUT)/replace_c.o

clean:
	$(RM) $(F_OBJECTS) $(C_OBJECTS) $(OUT)/replace.o $(OUT)/*.mod
	$(RM) $(CLI) $(LIB) $(OUT)/test_liminals $(OUT)/shared/bulk_scanner.mod $(OUT)/tests/bulk_scanner.mod
	$(RM) $(OUT)/version.inc $(OUT)/version.inc.tmp $(OUT)/explanations.inc

$(OUT)/%_c.o: %.c Makefile
	mkdir -p $(OUT)
	$(CC) $(CPPFLAGS) $(CFLAGS) -c $< -o $@

$(OUT)/%.o: %.f90 Makefile
	mkdir -p $(OUT)
	$(FC) -O3 -fopenmp $(FFLAGS) -J$(OUT) -c $< -o $@

# Each module's object is built in the same invocation as its .mod file.
# List USE dependencies so independent modules can compile in parallel.
$(OUT)/bulk.o: states.inc
$(OUT)/preprocess.o: $(OUT)/bulk.o $(OUT)/conditions.o
$(OUT)/expansion.o: $(OUT)/bulk.o $(OUT)/preprocess.o $(OUT)/conditions.o $(OUT)/syntax.o
$(OUT)/paths.o: $(OUT)/preprocess.o
$(OUT)/declarations.o: $(OUT)/bulk.o
$(OUT)/syntax.o: intrinsics.inc $(OUT)/declarations.o
$(OUT)/symbols.o: $(OUT)/bulk.o $(OUT)/declarations.o $(OUT)/syntax.o
$(OUT)/statistics.o: $(OUT)/bulk.o $(OUT)/syntax.o $(OUT)/declarations.o $(OUT)/symbols.o
$(OUT)/tag.o: $(OUT)/syntax.o $(OUT)/declarations.o $(OUT)/expansion.o
$(OUT)/documentation.o: $(OUT)/bulk.o $(OUT)/preprocess.o $(OUT)/expansion.o \
                        $(OUT)/paths.o $(OUT)/syntax.o $(OUT)/declarations.o $(OUT)/symbols.o
$(OUT)/project.o: $(OUT)/documentation.o $(OUT)/paths.o
$(OUT)/rst.o: markup.inc $(OUT)/documentation.o $(OUT)/project.o $(OUT)/graphs.o $(OUT)/paths.o
$(OUT)/format.o: $(OUT)/bulk.o $(OUT)/declarations.o $(OUT)/syntax.o $(OUT)/symbols.o $(OUT)/edits.o
$(OUT)/line_checks.o: $(OUT)/bulk.o $(OUT)/format.o $(OUT)/edits.o
$(OUT)/config.o: toml.inc $(OUT)/preprocess.o $(OUT)/paths.o $(OUT)/format.o
$(OUT)/diagnostics.o: $(OUT)/format.o $(OUT)/expansion.o $(OUT)/syntax.o $(OUT)/declarations.o $(OUT)/symbols.o
$(OUT)/main.o: completion.inc help.inc $(OUT)/version.inc $(OUT)/explanations.inc \
               $(filter-out $(OUT)/main.o,$(F_OBJECTS))

$(OUT)/version.inc: FORCE
	mkdir -p $(OUT)
	@echo "character(*), parameter :: version = '$(VERSION)'" > $@.tmp
	@cmp -s $@.tmp $@ || cp $@.tmp $@
	@rm -f $@.tmp

# Embed the same plain-text rule pages shipped with the Python package.
$(OUT)/explanations.inc: ../flint/formatting/explanations.txt Makefile
	mkdir -p $(OUT)
	awk '/^# / { print "case (\"" $$2 "\")"; blank=0; $$0=$$2 } \
	     /^$$/ { blank=1; next } \
	     { if (blank) print "print \047(a)\047, \"\""; blank=0; \
	       gsub(/"/,"\"\""); print "print \047(a)\047, \"" $$0 "\"" }' $< > $@

$(CLI): $(F_OBJECTS) $(C_OBJECTS)
	$(FC) -O3 -fopenmp $(FFLAGS) $^ -o $@

$(OUT)/test_liminals: bulk.f90 states.inc tests/liminals.f90 Makefile
	mkdir -p $(OUT)/tests
	$(FC) -g -fcheck=all -J$(OUT)/tests bulk.f90 tests/liminals.f90 -o $@

check: all $(OUT)/test_liminals
	$(OUT)/test_liminals
	FLINT_NATIVE=$(abspath $(CLI)) $(PYTHON) test_fast.py
	$(PYTHON) bulk.py fixtures --check
	$(PYTHON) project.py fixtures --verify --verify-cli $(CLI)

mom6-docs: $(CLI)
	$(PYTHON) verify_docs.py $(CLI) $(MOM6)

mom6: $(CLI)
	test -f $(MOM6)/config_src/memory/dynamic_symmetric/MOM_memory.h
	$(PYTHON) bulk.py $(MOM6)/src --check
	$(PYTHON) project.py $(MOM6)/src -I $(MOM6)/config_src/memory/dynamic_symmetric \
	    --mom6-baseline --max-ms $(MAX_MS) --verify-cli $(CLI)
