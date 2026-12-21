# Native executable only. The optional Python scanner is built by make -C fortran.
.PHONY: all install uninstall check check-native clean
all:
	$(MAKE) -C fortran cli

install uninstall check check-native clean:
	$(MAKE) -C fortran $@
