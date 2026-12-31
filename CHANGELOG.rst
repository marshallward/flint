=========
Changelog
=========

Unreleased
==========

* Explain a selected expression with ``flint explain FILE:LINE:COLUMN``.
  Follow inferred types, kinds, shapes and argument checks through its
  operands. Show known extents, lower bounds and integer values in ``inspect``.

* Navigate declarations and bound references by name or source position
  with ``definition``, ``references`` and ``inspect``. Show both call
  directions with ``hierarchy``. Preview a scope-aware ``rename`` with
  ``--diff`` and apply it with ``--write``.
* Add optional module relationships and source links to ``docs generate``
  with ``--module-links`` and ``--source-url``.

* Protect named program units with ``format.protect`` in ``flint.toml``.
  Add native policies for tab expansion, comment and directive layout,
  blank lines, delimiter spacing, case, declaration and expression
  wrapping, explicit unit endings and import ordering.

* Add native block and continuation indentation fixes, column alignment,
  independent spacing controls and keyword case. Opt in to call wrapping,
  symbolic comparisons and splitting semicolon-separated statements with
  ``--only`` or ``format.rules``. Use per-rule ``fix = false`` for reports.

* Native ``flint format`` can trim trailing whitespace, limit consecutive
  blank lines and add a missing final newline. Select cleanup rules with
  ``--only`` and preview changes with ``--diff``. Existing configurations
  retain their previous write behavior.

0.2.0 (2026-12-29)
==================

The native ``flint`` command can now trace control flow and data
dependencies within a procedure. Use ``flint cfg NAME --vectorize``
to find loops worth checking against compiler remarks. The report
preserves unresolved effects and does not certify parallel safety.

Loop analysis and SIMD advice
-----------------------------

* Report isolated pointer array destinations with an association and
  stride warning. Suggest private copies for selected local temporaries
  in counted nests while retaining their storage dependencies.
* Identify candidate scalar and array-element sums, products, minima
  and maxima in ``cfg --vectorize``. Report numerical cautions and
  preserve the underlying loop-carried dependencies.
* Report candidate distances for repeated element updates in counted
  loop nests. Use invariant inner starts to resolve shifted accesses.
  ``--vectorize`` flags repeated reads and writes for reduction review.
* Report read-only pointer and TARGET array inputs as warnings when
  a counted loop writes only independent local elements and counters.
  Keep the original reference and alias cause in loop and SIMD reports.
* Distinguish invariant incoming scalars from loop dependencies in
  counted loops. Recognize inner counters reinitialized before use
  in perfectly nested counted loops. ``--reaching`` and ``--data-deps``
  retain the original uncertainty.
* Add ``flint cfg NAME --vectorize`` for per-loop SIMD advice in text
  or JSON, including subscript patterns, steps, trip counts, dependency
  evidence and numerical warnings. The text overview groups examples
  by concern. Use ``--candidates``, ``--obstacles`` or ``--detailed``
  to inspect the underlying loops. ``--strict-ieee`` promotes potential
  IEEE effects from detailed evidence to overview warnings.
* Share statement effects and forward CFG indexing in the native
  ``analyze_dependencies`` inquiry used by ``--data-deps`` and
  ``--loop-deps``. Retain only active effect entries for comparison.
* Reject native dependency queries that mix source snapshots or procedure
  ranges, and loop summaries requested from incomplete graph passes.
* Identify the reference and cause of array uncertainty in dependency
  reports. Keep separate conflicts in nested concurrent loops. Native
  ``data_node%array_issues`` replaces the previous loop scope fields.
* Narrow unresolved array dependencies to the affected loops in a nest
  and recognize a private counted loop index in ``DO CONCURRENT``.
* ``--loop-deps`` separates IEEE environment warnings and uncertain
  incoming scalars that remain invariant in ``DO CONCURRENT`` from
  unresolved loop dependencies. Dependency searches also track scalar
  reads through known intrinsic arguments.
* Dependency reports recognize ``DO CONCURRENT`` indices and mask reads,
  flag unordered conflicts and distinguish IEEE and alias uncertainty.
* ``flint cfg NAME --loop-deps`` reports potential loop-carried scalar
  and array dependencies and unresolved effects for each reachable ``DO``.
* ``flint cfg NAME --data-deps`` adds candidate array RAW, WAR and WAW
  edges with iteration distances and flags unresolved array accesses.
* ``iteration_distance`` in ``flint_flow`` computes candidate signed
  distances between array accesses in counted and concurrent loop nests.
* ``iteration_overlap`` in ``flint_flow`` compares array accesses in separate
  statements for a specified loop iteration, allowing inner indices to vary.
* Statement effects bind simple array subscripts to counted ``DO`` and
  ``DO CONCURRENT`` indices. The native overlap query compares their
  literal offsets within a single statement evaluation.
* ``flint cfg NAME --data-deps`` graphs possible scalar read-after-write,
  write-after-read and write-after-write dependencies within a procedure
  in text, Graphviz DOT or JSON.
* Reaching definitions can preserve independent scalar values across
  validated pure function references and simple pure subroutine calls.
* ``flint cfg NAME --reaching`` uses declarations from other input files
  to resolve imported types, array subscripts and procedure interfaces.
* ``flint cfg NAME --reaching`` preserves independent scalar definitions
  across allocation, reallocation and deallocation of intrinsic objects.
* ``flint cfg NAME --reaching`` preserves the sources of independent
  local scalars across direct writes to arrays and components.
* ``flint cfg NAME --reaching`` traces direct scalar reads to possible
  assignments and reports uncertainty in text or JSON.

Control flow and project analysis
---------------------------------

* ``flint cfg NAME --loops`` finds natural loops and reports their
  nesting, member blocks, back edges and exits in text, JSON and DOT.
* ``flint cfg NAME --dominators`` reports immediate dominators and
  post-dominators in text, JSON and annotated DOT graphs.
* ``flint cfg`` validates graphs and marks unreachable blocks. Run
  ``flint cfg --unreachable src/`` to review findings across procedures.
* ``flint cfg NAME`` shows a procedure's control-flow graph, with
  source-backed basic blocks, labelled transfers, DOT and JSON output.
* ``flint complexity`` ranks procedures and main programs by cyclomatic
  complexity, with nesting depth, statement counts and optional JSON output.
* The native CLI now discovers unique headers recursively in selected
  directories after normal include lookup. Ambiguous matches list the
  candidates. Use ``-I`` to choose one or ``--strict-includes`` to
  disable discovery.
* ``flint coupling`` ranks modules by direct consumers and reports direct
  and transitive dependency counts. Use ``--json`` to inspect the links.
  Unresolved imports are treated as external with a warning unless
  ``--strict`` is set.
* Inspect declarations, associations, procedure signatures and statement
  effects with ``flint symbols``, ``imports``, ``procedures`` and ``effects``.
  Each command supports line-delimited JSON and additional dependency sources.
  Use ``flint imports --unused`` to review unreferenced ``ONLY`` names.
  ``flint procedures --unused`` finds public module procedures with no
  known consumers in the selected project.
  ``flint procedures --unused-arguments`` reports dummy arguments with
  no apparent references, including their positions and known intents.
* ``flint dependencies`` lists compilation prerequisites for Fortran
  sources, including module imports, submodule parents and nested headers.
  Use ``--make`` for GNU Make rules, ``--dot`` for Graphviz or ``--json``
  for file records.
* Flint now regenerates and checks its own ``mk/dependencies.mk`` without
  Python. GNU Make discovers the native sources by directory.

0.1.0 (2026-12-21)
==================

Since 0.0.1, Flint has gained a standalone command-line tool written
in Fortran. You can explore a project, trace calls across modules,
preview source edits and generate reference documentation without
building the project you're inspecting.

Upgrading from 0.0.1
--------------------

* **The ``flint`` command now runs the native executable.** On Linux
  with glibc, build it with GNU Make, GNU Fortran 10 or newer or Intel
  ``ifx``, OpenMP and a C compiler. Run ``make``, ``make check``
  and ``make install``. These steps require no Python installation.
  The default install location is ``~/.local/bin/flint``.
* Install the optional Python package with ``python -m pip install ./python``
  from the repository root. It installs ``flint-py``. Use that name or
  ``python -m flint`` in scripts that depend on the Python implementation.
  An older Python installation may still supply a ``flint`` launcher.
  Check ``command -v flint`` if you see the old interface.
* ``flint format`` now checks formatting. Use ``flint tag`` to inspect
  statement classifications and ``flint format --diff`` to preview fixes.
* ``flint docs generate`` reads comments as plain prose by default.
  Select ``--markup rst`` or ``--markup doxygen`` for marked-up comments.
  The aliases ``gendoc`` and ``check-docs`` remain available.
* Q-exponent real literals are rejected by default. Use ``--no-standard``
  to accept them, or ``standard=False`` with the Python API.

Exploring a project
-------------------

* ``flint index`` summarizes a source tree. ``--extended`` adds physical
  line categories, derived types, interfaces and declaration counts.
  ``flint outline`` shows nested scopes and their line numbers.
* ``flint find`` searches for identifiers and component chains across
  continuation lines, ignoring case, comments and string contents.
* ``flint calls`` and ``flint callers`` follow links between procedures.
  ``flint extends`` shows descendants of a derived type. Use ``--depth``
  to follow more levels and ``--json`` for machine-readable results.
* ``flint uses`` locates resolved imports, calls and selected type
  references, including renamed imports. Include the definition and
  its clients in the input. Qualify ambiguous names with ``module::name``.
* ``flint macros`` lists names tested, defined and undefined in CPP
  directives. Supply a name to see the directives and source locations.
* ``make install`` includes completions for Bash, Zsh, Fish and tcsh.

Source preservation and preprocessing
-------------------------------------

* The scanner retains the original bytes, including comments, whitespace,
  continuation markers, line endings and inactive preprocessor branches.
  ``flint lexemes`` exposes the byte ranges. ``flint tag --json`` reports
  statement structure, declarations and macro expansion locations.
* Use ``--cpp``, ``-D``, ``-U`` and ``-I`` to analyze a build configuration.
  Flint tracks definitions and undefinitions in source order, follows
  nested includes and expands object and function macros in supported
  statements and conditions. Documentation commands select active branches
  automatically.

Formatting
----------

* Configure checks in ``flint.toml`` or select rules with ``--only`` and
  ``--skip``. Use ``--list-rules`` and ``--explain RULE`` for details.
* ``--write`` applies spacing fixes around assignments and operators
  and after commas in calls. The formatter checks each file against the
  bytes it analyzed before replacing it. Changes to earlier files are
  retained if a later file fails.
* Physical line checks, indentation and real addition grouping report
  findings without rewriting source. Exit status is 0 for clean or fixed
  files, 1 for remaining findings and 2 for errors.

Source documentation
--------------------

* ``flint docs check`` reports missing descriptions by file and line.
  Use ``--strict`` for wider coverage and ``--arguments`` for dummy
  arguments. Flint recognizes ``!>``, ``!<`` and ``!!`` markers.
* ``flint docs generate`` writes reStructuredText reference pages with
  optional cross-module links, an index, diagnostic reports and caller
  and callee graphs in DOT or D2 format.

Optional Python package
-----------------------

* The Python tools require Python 3.10 or newer. The package now uses
  ``pyproject.toml`` and supports ``python -m flint``.
* Expanded declaration analysis, procedure bindings, generic interfaces,
  macro handling and source-location tracking. Added variable source and
  documentation views and traversal helpers for custom checks.
* Added reusable documentation snapshots, separate rendering APIs and
  optional SVG call graphs through Graphviz. Review custom integrations
  against the `Python guide <python/docs/guide.rst>`_.

Known limitations
-----------------

Flint performs structural analysis. Type checking, generic overload
selection and dynamic dispatch remain incomplete. The navigation commands
show relationships Flint can establish from the selected files. See
`supported scope and limitations <docs/limitations.rst>`_.
