FC = gfortran
PYTHON ?= python3
OUT = ../build/fortran
CLI = $(OUT)/flint
LIB = $(OUT)/libflint_scan.so
MOM6 = ../samples/mom6
MAX_MS ?= 100
export OMP_NUM_THREADS ?= 6
export OMP_DYNAMIC = FALSE

.PHONY: all check mom6
all: $(CLI) $(LIB)

$(LIB): bulk.f90 states.inc Makefile
	mkdir -p $(OUT)/shared
	$(FC) -O3 -frecursive -fPIC -shared -J$(OUT)/shared bulk.f90 -o $@

SOURCES = bulk.f90 conditions.f90 preprocess.f90 main.f90

$(CLI): $(SOURCES) states.inc Makefile
	mkdir -p $(OUT)
	$(FC) -O3 -fopenmp $(FFLAGS) -J$(OUT) $(SOURCES) -o $@

$(OUT)/test_liminals: bulk.f90 states.inc tests/liminals.f90 Makefile
	mkdir -p $(OUT)/tests
	$(FC) -g -fcheck=all -J$(OUT)/tests bulk.f90 tests/liminals.f90 -o $@

check: all $(OUT)/test_liminals
	$(OUT)/test_liminals
	FLINT_NATIVE=$(abspath $(CLI)) $(PYTHON) test_fast.py
	$(PYTHON) bulk.py fixtures --check
	$(PYTHON) project.py fixtures --verify --verify-cli $(CLI)

mom6: $(CLI)
	test -f $(MOM6)/config_src/memory/dynamic_symmetric/MOM_memory.h
	$(PYTHON) bulk.py $(MOM6)/src --check
	$(PYTHON) project.py $(MOM6)/src -I $(MOM6)/config_src/memory/dynamic_symmetric \
	    --mom6-baseline --max-ms $(MAX_MS) --verify-cli $(CLI)
