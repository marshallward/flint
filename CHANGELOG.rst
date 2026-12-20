=========
Changelog
=========

Unreleased
==========

Flint has grown from an early Fortran analysis framework into a library and
command-line toolkit for source analysis, formatting checks, and reference
documentation. This release expands the parser and Python API and introduces
source-preserving spacing fixes and documentation completeness checks.

The changes below are relative to version 0.0.1.


Highlights
----------

* A redesigned ``flint format`` command reports formatting issues, previews
  spacing fixes with ``--diff``, and applies them with ``--write``.

* The new ``flint check-docs`` command identifies declarations with missing
  documentation, with optional stricter coverage and argument checks.

* Reference documentation generation now supports plain prose,
  reStructuredText, and a subset of Doxygen markup, along with cross-module
  links, module indexes, and call graphs.

* Expanded source analysis covers more declarations, procedure bindings,
  generic interfaces, and preprocessor constructs.


Formatting
----------

* Added configurable assignment, operator, and callable-comma spacing rules,
  with file and line diagnostics.

* Added indentation checks and a diagnostic for ungrouped additions of three or
  more terms where local type evidence identifies a real expression.  These
  checks report issues without rewriting them.

* Added project configuration through ``flint.toml`` and command-line options
  for selecting rules, excluding paths, and controlling spacing policies.

* Formatting report and diff modes return a nonzero exit status when issues
  remain. Source files are edited only when ``--write`` is requested.


Source documentation
--------------------

* Added documentation presence checks using explicit ``!>``, ``!<``, and
  ``!!`` markers, including declaration-group documentation.

* Added ``--strict`` and ``--arguments`` options to extend documentation
  requirements beyond the default policy.

* Reworked reference generation around reusable documentation snapshots and
  separate reStructuredText rendering APIs.

* Added cross-module reference resolution, an optional alphabetized module
  index, and reports for unresolved references and external dependencies.

* Added module-grouped call graphs with DOT and optional SVG output.
  SVG rendering requires Graphviz.

* Improved comment association, visibility handling, and documentation for
  interfaces, derived types, and external procedures.

* Documentation checking and generation now fail on reported incomplete
  parses rather than silently treating partial input as complete.


Parser and Python API
---------------------

* Expanded declaration analysis, including procedure pointers, type-bound
  procedure bindings, and generic operator and assignment interfaces.

* Added variable source and documentation views and unit traversal helpers
  for custom analysis.

* Added expansion of named-argument function-like macros, including nested
  invocations, while retaining original source spelling for rendering.

* Added limited evaluation of preprocessor conditional expressions and
  improved handling of inline comments and null preprocessor directives.

* Improved handling of continuation lines, semicolon-separated statements,
  labels, character kinds, keyword-like identifiers, and format descriptors.

* Improved preservation of line endings and support for UTF-8 byte order
  marks.

* Added explicit handling of nonstandard Q-exponent real literals through
  the ``standard`` API option and ``--no-standard`` CLI flag.

* Improved scanner performance and source-path handling, including symlinks
  and Windows paths.


Installation and development
----------------------------

* Requires Python 3.10 or newer.
* Modernized setuptools packaging with a ``pyproject.toml`` build definition.
* Added ``python -m flint`` as an alternative to the ``flint`` entry point.
* Added CI coverage across Python versions and Linux, macOS, and Windows,
  plus source distribution and wheel validation.
* Expanded the user guide, Python API documentation, and supported-scope
  documentation.

Upgrading from 0.0.1
--------------------

* ``flint format`` now provides diagnostics and explicit spacing edits instead
  of the earlier statement-printing behavior. Use ``--diff`` to preview edits.
* ``flint gendoc`` treats comments as plain prose by default. Select
  ``--markup doxygen`` for supported Doxygen markup or ``--markup rst`` for
  native reStructuredText.
* Q-exponent literals are rejected by default. Use ``--no-standard`` on a
  CLI subcommand or ``flint.parse(..., standard=False)`` to accept them.
  This option is not a complete Fortran standards validator.
* The source model and documentation APIs have evolved substantially.
  Review custom integrations against the `user and API guide
  <https://github.com/marshallward/flint/blob/main/docs/guide.rst>`_.
  Flint remains under active development, and its APIs may change.

Known limitations
-----------------

Flint performs structural analysis rather than compiler validation. Fortran
and preprocessing coverage remain partial; complete type checking, generic
overload selection, and dynamic-dispatch resolution are not provided.

Directory discovery selects ``.f90`` and ``.F90`` files. Indentation checks
do not support legacy label-terminated DO loops. The preprocessor does not
support variadic macros, stringification, token pasting, or function-like
macro expansion within ``#if`` expressions.

Documentation generation produces reference sources and optional graphs;
website rendering requires a separate tool. Call graphs show the calls Flint
can resolve, not necessarily every runtime call.

See `supported scope and limitations
<https://github.com/marshallward/flint/blob/main/docs/limitations.rst>`_
for details.
