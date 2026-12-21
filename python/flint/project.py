"""flint Project class

:copyright: Copyright 2021 Marshall Ward, see AUTHORS for details.
:license: Apache License, Version 2.0, see LICENSE for details.
"""
import os
from pathlib import Path
import sys

from flint.source import Source
from flint.units import Module


class Project(object):
    # TODO: make a control parameter
    extensions = ['.f90', '.F90']

    def __init__(self, *, standard=True):
        self.standard = standard
        # Source code
        self.path = None
        self.directories = []
        self.sources = []
        self.include_dirs = []

        # Program structure
        self.main = None
        self.modules = []
        self.externals = []
        # NOTE: Currently just a dict containing procedure names as keys, and
        #   returns the list of procedure names which call it.
        # TODO: Replace this with an actual call graph
        self.graph = {}

    # TODO: *paths is generally a bad idea for a public API.  I am only using
    #   it here to get sensible output in my MOM6 tests.
    def parse(self, *paths, excludes=None, followlinks=False, scanner_factory=None):
        excluded = {Path(p).resolve() for p in excludes or ()}

        def omitted(path):
            if not excluded:
                return False
            target = Path(path).resolve()
            return target in excluded or any(parent in excluded for parent in target.parents)

        filepaths = []
        for path in paths:
            if omitted(path):
                continue
            # Single files can be handled independently
            if os.path.isfile(path):
                filepaths.append(path)
                continue

            # Herein assume directories containing source files
            assert os.path.isdir(path)
            self.path = path

            discovered = []
            for root, dirs, files in os.walk(self.path, followlinks=followlinks):
                # Prune before descent. Check file targets too: a symlink
                # outside a skipped tree can still write into that tree.
                dirs[:] = sorted(d for d in dirs if not omitted(os.path.join(root, d)))
                self.directories.append(root)

                for fname in files:
                    fpath = os.path.join(root, fname)

                    if os.path.splitext(fname)[1] in Project.extensions and not omitted(fpath):
                        discovered.append(fpath)

            # Match native depth-first traversal, interleaving directories
            # and files by entry name while preserving explicit input order.
            filepaths.extend(sorted(discovered, key=lambda p: Path(p).parts))

        for fpath in filepaths:
            f90file = Source(standard=self.standard)
            f90file.include_paths = self.directories + self.include_dirs
            try:
                f90file.parse(fpath, graph=self.graph, scanner_factory=scanner_factory)
            except IOError:
                print('flint: {}: Unable to open file; skipping.'.format(fpath),
                      file=sys.stderr)
                continue

            self.sources.append(f90file)

        # Generate list of modules
        for src in self.sources:
            for unit in src.units:
                if isinstance(unit, Module):
                    self.modules.append(unit)
                else:
                    self.externals.append(unit)

        # Append the globals as a hidden module
        extmod = Module()
        for unit in self.externals:
            extmod.subprograms.append(unit)
        self.modules.append(extmod)
