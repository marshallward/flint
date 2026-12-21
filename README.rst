=====
Flint
=====

Flint is a native Fortran source analysis toolkit (``flint``) and a Python
library with its own command-line toolkit (``flint-py``).

Flint provides an API for exploring and analyzing source code, and making
precise, context-aware changes where needed.  Command-line tools built on this
API cover common tasks, from linter-style checks to higher-level features such
as comment analysis and documentation generation.

Flint is under active development.  Its analysis is structural rather than a
substitute for compiler validation, and its APIs may change.


Native Fortran source index
===========================

For fast source navigation on Linux, build the standalone ``flint``
command with GNU Make, an OpenMP Fortran compiler (GNU Fortran 12 or
newer, or Intel ``ifx``), and a C compiler. No Python installation is required::

   make
   make install
   flint outline fortran/
   flint tag --cpp fortran/fixtures/geometry.F90
   flint find scan_file fortran/
   flint format --diff fortran/
   flint docs check fortran/fixtures/
   flint docs generate fortran/fixtures/ -o reference/

The default destination is ``~/.local/bin``; add it to ``PATH`` if needed.
To select a versioned compiler and run the native checks before installing,
use ``make check-native FC=gfortran-12`` and ``make install FC=gfortran-12``.
For Intel oneAPI, load the compiler environment and use ``FC=ifx``.
See `installation and CLI options <fortran/README.rst>`_ for details.
``make install`` includes tab completion for Bash, Zsh, Fish and tcsh. See
`shell setup <fortran/README.rst#tab-completion>`_ for manual activation.

The CLI indexes all branches by default. Use ``--cpp``, ``-D``, ``-U`` or
``-I`` to select active source for a build configuration.
``flint tag`` labels statements and ``flint tag --json`` exposes nested
scopes and the original byte ranges of declarations and their entities.
Native ``docs check`` and ``docs generate`` select active branches automatically
and share a documentation model. Use ``-I`` and ``-D`` for your build.
Native ``flint format`` reads ``flint.toml`` and checks all ten formatting
rules. ``--write`` fixes assignment, operator and callable comma spacing.
Whitespace, line length, indentation and real addition grouping checks
are diagnostic only.
The optional Python interface adds scoped reference searches and rename
previews. See the
`MOM6 benchmarks <fortran/performance.rst>`_ for indexing and parsing times.


Python toolkit
==============

The Python tools require Python 3.10 or newer. From a source checkout::

   python -m venv .venv
   source .venv/bin/activate
   python -m pip install .
   flint-py --help

Use ``flint-py`` or ``python -m flint`` for the commands below. Reinstall
older Python packages to replace their ``flint`` launcher with ``flint-py``.
On Windows, activate the environment with ``.venv\Scripts\activate`` in Command
Prompt. Graphviz is optional and is needed only to render SVG call graphs.

Commands accept source files or directories.  Directory discovery selects
``.f90`` and ``.F90`` files.  Use ``-I include/`` to supply additional include
directories and ``--exclude vendor/`` to omit dependency trees.


Check formatting
----------------

Report spacing and indentation issues, preview spacing fixes, or apply them::

   flint-py format src/
   flint-py format --diff src/
   flint-py format --write src/

Files are edited only with ``--write``. Physical line checks, indentation
and real-addition grouping report issues without changing them. All modes
return a nonzero exit status when issues remain.

Use ``flint-py format --list-rules`` to see available rules and
``flint-py format --explain operator-spacing`` to explore one in detail.
Project settings can be stored in ``flint.toml``.


Check source documentation
--------------------------

Find declarations with missing documentation::

   flint-py docs check src/

The default policy checks concrete derived types, named interfaces and generic
bindings, module variables, and type components, with some exclusions.  Add
``--strict`` to also require descriptions for modules and procedures, among
other entities; add ``--arguments`` to check dummy arguments.  Documentation
uses explicit ``!>``, ``!<``, or ``!!`` markers.  Missing required
documentation produces a nonzero exit status.


Generate reference documentation
--------------------------------

Generate reStructuredText reference pages from source comments::

   flint-py docs generate src/ -o reference/

For large projects, use ``-j 6`` to extract documentation in six worker
processes. From a Linux checkout, ``make -C fortran`` also enables the
Fortran scanner with ``python -m flint docs generate --native -j 6 src/ -o reference/``.

Comments are treated as plain prose by default.  Use ``--markup rst`` for
native reStructuredText or ``--markup doxygen`` for supported Doxygen markup.
Flint generates reference sources, not a complete website; render the pages
with a separate reST tool.  Cross-module HTML links, indexes, and call graphs
are available through additional options.

Run ``flint-py --help`` or ``flint-py COMMAND --help`` for Python command-line options.
``python -m flint`` provides the same interface. Use ``format`` for lint
diagnostics and ``tag`` for statement tags.


Using Flint from Python
=======================

Parse a project and list its named modules and derived types::

   import flint

   project = flint.parse("src")
   for module in project.modules:
       if not module.name:
           continue
       print(module.name)
       for dtype in module.derived_types:
           print("  ", dtype.name)

The same parsed source can support custom checks, documentation extraction,
and formatting analysis.


Documentation
=============

See the `documentation index <docs/index.rst>`_ for detailed usage:

* `Command-line tools <docs/guide.rst#commands>`_.
* `Formatting rules <docs/guide.rst#formatting-rules>`_ and
  `project configuration <docs/guide.rst#project-formatting-configuration>`_.
* `Documentation checks and generation <docs/guide.rst#documentation-generation>`_.
* `Python API and custom checks <docs/guide.rst#development-api>`_.
* `Parser architecture <docs/guide.rst#how-it-works>`_.
* `Supported scope and limitations <docs/limitations.rst>`_.

Fortran and preprocessor coverage is partial.  Flint does not provide complete
type checking, overload selection, or dynamic-dispatch resolution.


Development
===========

Install an editable checkout and run the test suite::

   python -m pip install -e . docutils
   python -m unittest discover -s test -v

Some optional tests require Graphviz or external project tooling.


License
========

Flint is distributed under the `Apache License, Version 2.0 <LICENSE>`_.
See also `NOTICE <NOTICE>`_ and `AUTHORS <AUTHORS>`_.
