=====
Flint
=====

Flint is a command-line tool written in Fortran for exploring and
maintaining Fortran source code. Use it to find
where a name appears, see how a module is organized, review formatting
changes, or generate reference pages from source comments.

The standalone ``flint`` command works directly on source files. You
don't need to build the project you're inspecting or install Python.
It analyzes free-form and fixed-form files in the same project.
See `source selection <docs/cli.rst#source-selection>`_ for filename
conventions and overrides. Formatting is limited to free form.


Build and install
=================

On Linux with glibc, you'll need GNU Make, GNU Fortran 10 or newer with
OpenMP, a C compiler and the usual system development tools. From the
root of this checkout::

   make -j4
   make check
   make install
   export PATH="$HOME/.local/bin:$PATH"
   flint --help

To try Flint without installing it, run ``./build/flint`` after
the first step. To select a different compiler, set ``export FC=gfortran-12``
or load the Intel oneAPI environment and set ``export FC=ifx`` before
building. See `installation options <docs/cli.rst#standalone-fortran-cli>`_
and `shell completion <docs/cli.rst#tab-completion>`_.


Try it on the included example
==============================

Start with a directory containing a program and the module it uses::

   $ flint outline tests/fixtures/
   tests/fixtures/demo.f90
   1  program demo

   tests/fixtures/geometry.F90
   1  module geometry
   5  └── function area

Find where the program uses ``area``::

   $ flint find area tests/fixtures/demo.f90
   tests/fixtures/demo.f90:2:23:   use geometry, only: area
   tests/fixtures/demo.f90:4:24:   if (x.gt.1) print *, AREA(x, 3) ! area

Flint finds the import and the uppercase call. The comment on line 4
and the word inside a continued string don't count as matches. ``find``
matches whole names by spelling, even across unrelated scopes.

To ask about a particular definition, give Flint both the program
and its module. These commands show who calls ``area`` and where the
program imports and calls it::

   flint callers area tests/fixtures/
   flint uses geometry::area tests/fixtures/

Preview a change to the comparison on line 4::

   flint format --only operator-spacing --diff tests/fixtures/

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
   flint symbols src/
   flint inspect readings::station::temperature tests/corpus/stations
   flint explain tests/corpus/stations/report.f90:8:48 tests/corpus/stations
   flint imports src/
   flint imports --unused src/
   flint procedures src/
   flint procedures --unused src/
   flint procedures --unused-arguments src/
   flint effects src/
   flint dependencies --make tests/corpus/stations
   flint coupling tests/corpus/stations
   flint complexity tests/corpus/stations
   flint cfg report tests/corpus/stations
   flint cfg --unreachable tests/corpus/stations
   flint macros src/
   flint find 'grid%area' -C 2 src/
   flint tag --expressions tests/fixtures/demo.f90
   flint tag --tree -L 4 tests/fixtures/demo.f90
   flint format --diff src/
   flint docs check src/
   flint docs generate src/ -o reference/

``find`` recognizes component chains even when spaces or continuation
lines separate their parts. ``-C 2`` shows two lines of context on each side.
Use `calls, callers and extends <docs/cli.rst#project-navigation>`_
to follow procedure calls and type inheritance across files.
Use `dependencies <docs/cli.rst#compilation-dependencies>`_ to inspect
module imports and includes or generate GNU Make prerequisites.
Use `coupling <docs/cli.rst#module-coupling>`_ to see which modules
have the most consumers and how far their dependencies reach.
It warns about unresolved imports and counts only local providers.
Use ``flint coupling --strict`` to treat unresolved imports as errors.
Use `complexity <docs/cli.rst#procedure-complexity>`_ to rank procedures
by cyclomatic complexity and compare nesting depth and statement counts.
Use `cfg <docs/cli.rst#control-flow-graphs>`_ to follow branches and loops
within a procedure or export its graph as DOT or JSON.
Add `--dominators <docs/cli.rst#dominators-and-post-dominators>`_ to
see which blocks every path to or from a given block must pass through.
Use `--loops <docs/cli.rst#natural-loops>`_ to inspect loop headers,
nesting and exits, including loops formed with ``GO TO``.
Use `--reaching <docs/cli.rst#reaching-definitions>`_ to trace possible
sources of scalar values across branches and loop iterations.
Use `--data-deps <docs/cli.rst#data-dependencies>`_ to inspect candidate
scalar and array dependencies and
`--loop-deps <docs/cli.rst#loop-carried-dependencies>`_ to find which
loops may carry them. Use `--vectorize <docs/cli.rst#vectorization-advice>`_
to review SIMD opportunities, reduction candidates, possible private
temporaries and array access patterns alongside compiler remarks.
These experimental reports cannot certify
parallel safety.
Use ``flint cfg --unreachable src/`` to find code with no path from a
procedure entry point.
The `semantic reports <docs/cli.rst#semantic-reports>`_ show declarations,
renames, procedure signatures and possible effects at each statement.
Use `explain <docs/cli.rst#expression-inspection>`_ on a name, literal
or operator to see the inferred type, kind, rank and shape and follow
the operands back to their declarations.

For projects with conditional compilation, compare all occurrences with
those active in a particular build::

   flint find temperature src/
   flint find temperature -DDEBUG -I include/ src/

``-D``, ``-U`` and ``-I`` enable preprocessing. Use ``--cpp`` to select
active branches without extra definitions. Documentation, dependencies,
coupling, complexity and CFG reports always select active branches. Flint looks for missing
headers in the directory trees you selected. Use ``-I`` to choose between
matching headers or ``--strict-includes`` to disable this fallback.

Use ``flint format --list-rules`` to see available checks and
``flint format --explain operator-spacing`` to read a rule. The formatter
reads ``flint.toml``. Select rules independently for whitespace, indentation,
alignment, spelling, line wrapping and import ordering. For example::

    flint format --only indentation,assignment-spacing --diff src/
    flint format --only indentation,assignment-spacing --write src/

Use ``format.exclude`` for whole files and ``format.protect`` for named
program units in ``flint.toml``. See the `native formatter reference
<docs/cli.rst#native-formatter>`_ for rule settings and safety limits.

``docs generate`` writes reStructuredText pages, one per module. Use a
dedicated output directory because matching pages are replaced.
See the `native CLI reference <docs/cli.rst>`_ or run
``flint COMMAND --help`` for more examples.


Documentation
=============

See the `documentation index <docs/index.rst>`_ for detailed usage:

* `Source selection <docs/cli.rst#source-selection>`_ and
  `statement tags <docs/cli.rst#statement-tags-and-declaration-spans>`_.
* `Expression roles and token ranges <docs/cli.rst#expression-regions>`_.
* `Formatting and configuration <docs/cli.rst#native-formatter>`_.
* `Documentation checks and generation <docs/cli.rst#native-documentation>`_.
* `MOM6 benchmarks <docs/performance.rst>`_.
* `Fortran frontend library <docs/frontend.rst>`_.
* `Optional Python package and flint-py <python/docs/guide.rst>`_.
* `Changelog and upgrading from 0.0.1 <CHANGELOG.rst>`_.
* `Supported scope and limitations <docs/limitations.rst>`_.

Flint is under active development and its APIs may change.
Fortran and preprocessor coverage is partial. Flint does not provide complete
type checking, overload selection, or dynamic-dispatch resolution.


Development
===========

The executable and its analysis library live in ``src/``. See the
`source tree and dependency graph <docs/architecture.rst#source-tree>`_.
Run these targets from the repository root:

* ``make check`` runs the standalone tests in ``tests/`` without Python.
* ``make check-integration`` exercises the CLI and compares results with
  the Python implementation. Select a topic with
  ``make check-integration TEST_FLAGS="-p test_coarrays.py"``.
* ``make check-python`` runs the optional package's own tests.
* ``make check-all`` runs all three suites.
* ``make source-graph`` uses Flint to write ``build/source-graph.dot``.
* ``make update-dependencies`` refreshes ``mk/dependencies.mk`` after
  changes to Fortran imports or includes. Commit the fragment with the
  source changes. ``make check-dependencies`` checks it without rewriting it.
* ``make source-views`` uses Graphviz to build a browsable report at
  ``build/source-views/index.html``.
* ``make self-analysis`` also reports assignment and access coverage on Flint.
* ``make benchmark`` measures the checked-in `station project <tests/corpus/stations>`_
  and Flint's own sources. The tests and default benchmarks need no
  external sample checkouts.

See the `Python guide <python/docs/guide.rst#installation>`_ for test
dependencies. The scripts in ``tools/`` regenerate scanner tables,
benchmark the frontend and compare results on larger projects.


License
========

Flint is distributed under the `Apache License, Version 2.0 <LICENSE>`_.
See also `NOTICE <NOTICE>`_ and `AUTHORS <AUTHORS>`_.
