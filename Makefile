# Native executable only. The optional Python scanner is built by make -C fortran.
.PHONY: all install uninstall check
all:
	$(MAKE) -C fortran cli

install uninstall check:
	$(MAKE) -C fortran $@
