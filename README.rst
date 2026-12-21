=====
Flint
=====

Flint helps you explore and maintain Fortran source code. Use it to find
where a name appears, see how a module is organized, review formatting
changes, or generate reference pages from source comments.

The standalone ``flint`` command works directly on source files. You
don't need to build the project you're inspecting or install Python.
For custom analysis in Python, see the `Python toolkit`_.


Build and install
=================

On Linux with glibc, you'll need GNU Make, GNU Fortran 12 or newer with
OpenMP, a C compiler and the usual system development tools. From the
root of this checkout::

   make -j4
   make check-native
   make install
   export PATH="$HOME/.local/bin:$PATH"
   flint --help

To try Flint without installing it, run ``./build/fortran/flint`` after
the first step. To select a different compiler, set ``export FC=gfortran-12``
or load the Intel oneAPI environment and set ``export FC=ifx`` before
building. See `installation options <fortran/README.rst#standalone-fortran-cli>`_
and `shell completion <fortran/README.rst#tab-completion>`_.


Try it on the included example
==============================

Start with a directory containing a program and the module it uses::

   $ flint outline fortran/fixtures/
   fortran/fixtures/demo.f90
   1  program demo

   fortran/fixtures/geometry.F90
   1  module geometry
   5  └── function area

Find where the program uses ``area``::

   $ flint find area fortran/fixtures/demo.f90
   fortran/fixtures/demo.f90:2:23:   use geometry, only: area
   fortran/fixtures/demo.f90:4:24:   if (x.gt.1) print *, AREA(x, 3) ! area

Flint finds the import and the uppercase call. The comment on line 4
and the word inside a continued string don't count as matches. ``find``
matches whole names by spelling, even across unrelated scopes.

To ask about a particular definition, give Flint both the program
and its module. These commands show who calls ``area`` and where the
program imports and calls it::

   flint callers area fortran/fixtures/
   flint uses geometry::area fortran/fixtures/

Preview a change to the comparison on line 4::

   flint format --only operator-spacing --diff fortran/fixtures/

The relevant lines of the patch are::

   -  if (x.gt.1) print *, AREA(x, 3) ! area
   +  if (x .gt. 1) print *, AREA(x, 3) ! area

The preview exits with status 1 because it found an issue. It leaves
the file untouched. Replace ``--diff`` with ``--write`` to apply the fix.

For a larger example, `trace a call through MOM6 <docs/tracing-a-call.rst>`_.
Start with a subroutine name and find the experiment setting that
determines whether the ocean model calls it.


Use Flint on your project
=========================

Replace ``src/`` with a source file or directory. For example::

   flint index src/
   flint macros src/
   flint find 'grid%area' -C 2 src/
   flint format --diff src/
   flint docs check src/
   flint docs generate src/ -o reference/

``find`` recognizes component chains even when spaces or continuation
lines separate their parts. ``-C 2`` shows two lines of context on each side.
Use `calls, callers and extends <fortran/README.rst#project-navigation>`_
to follow procedure calls and type inheritance across files.

For projects with conditional compilation, compare all occurrences with
those active in a particular build::

   flint find temperature src/
   flint find temperature -DDEBUG -I include/ src/

``-D``, ``-U`` and ``-I`` enable preprocessing. Use ``--cpp`` to select
active branches without extra definitions. Documentation commands always
select active branches and accept the same build options.

Use ``flint format --list-rules`` to see available checks and
``flint format --explain operator-spacing`` to read a rule. The formatter
reads ``flint.toml``. It can fix spacing around assignments and operators
and after commas in calls. Checks such as indentation, line length and
real addition grouping report findings without rewriting the source.

``docs generate`` writes reStructuredText pages, one per module. Use a
dedicated output directory because matching pages are replaced.
See the `native CLI reference <fortran/README.rst>`_ or run
``flint COMMAND --help`` for more examples.


Python toolkit
==============

The Python tools require Python 3.10 or newer. From a source checkout::

   python -m venv .venv
   source .venv/bin/activate
   python -m pip install .
   flint-py --help

Use ``flint-py`` or ``python -m flint`` for the Python commands. Reinstall
older Python packages to replace their ``flint`` launcher with ``flint-py``.
On Windows, activate the environment with ``.venv\Scripts\activate`` in Command
Prompt. Graphviz is optional and is needed only to render SVG call graphs.

The `Python guide <docs/guide.rst>`_ covers ``flint-py format``,
``flint-py docs`` and ``flint-py tag``. To list named modules and
derived types from a Python script::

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

* `Source selection <fortran/README.rst#source-selection>`_ and
  `statement tags <fortran/README.rst#statement-tags-and-declaration-spans>`_.
* `Formatting and configuration <fortran/README.rst#native-formatter>`_.
* `Documentation checks and generation <fortran/README.rst#native-documentation>`_.
* `MOM6 benchmarks <fortran/performance.rst>`_.
* `Python API and custom checks <docs/guide.rst#development-api>`_.
* `Parser architecture <docs/guide.rst#how-it-works>`_.
* `Supported scope and limitations <docs/limitations.rst>`_.

Flint is under active development and its APIs may change.
Fortran and preprocessor coverage is partial. Flint does not provide complete
type checking, overload selection, or dynamic-dispatch resolution.


Development
===========

Run ``make check-native`` for the standalone tests. ``make check`` adds
Python integration tests. To work on the Python package and run its suite::

   python -m pip install -e . docutils
   python -m unittest discover -s test -v

Some optional tests require Graphviz or external project tooling.


License
========

Flint is distributed under the `Apache License, Version 2.0 <LICENSE>`_.
See also `NOTICE <NOTICE>`_ and `AUTHORS <AUTHORS>`_.
