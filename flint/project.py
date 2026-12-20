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
        # Set up the exclusion list
        if excludes:
            exclude_dirs = {os.path.normcase(os.path.realpath(p)) for p in excludes}
        else:
            exclude_dirs = []

        filepaths = []
        for path in paths:
            # Single files can be handled independently
            if os.path.isfile(path):
                filepaths.append(path)
                continue

            # Herein assume directories containing source files
            assert os.path.isdir(path)
            self.path = path

            discovered = []
            for root, dirs, files in os.walk(self.path, followlinks=followlinks):
                dirs.sort()
                self.directories.append(root)

                # Skip any excluded directories
                if os.path.normcase(os.path.realpath(root)) in exclude_dirs:
                    continue

                for fname in files:
                    fpath = os.path.join(root, fname)

                    if os.path.splitext(fname)[1] in Project.extensions:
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
