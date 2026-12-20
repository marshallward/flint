# Native executable only. The optional Python scanner is built by make -C fortran.
.PHONY: all install uninstall check clean
all:
	$(MAKE) -C fortran cli

install uninstall check clean:
	$(MAKE) -C fortran $@
