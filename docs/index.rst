===================
Flint documentation
===================

Start with `installation <../README.rst#build-and-install>`_ and
`a worked example <../README.rst#try-it-on-the-included-example>`_.

Native command-line tool (flint)
================================

* `Walkthrough: Which time-stepping scheme does MOM6 use? <tracing-a-call.rst>`_
  Follow a call across modules and trace a runtime switch back to its default.
* `Installing and selecting a compiler <../fortran/README.rst#standalone-fortran-cli>`_
  and `shell completion <../fortran/README.rst#tab-completion>`_.
* `Finding names <../fortran/README.rst#finding-names>`_,
  `reading an outline <../fortran/README.rst#reading-an-outline>`_ and
  `project statistics <../fortran/README.rst#project-statistics>`_.
* `Call trees, type hierarchies and references <../fortran/README.rst#project-navigation>`_
  and `CPP macro inventory <../fortran/README.rst#macro-inventory>`_.
* `Selecting files and preprocessor branches <../fortran/README.rst#source-selection>`_.
* `Checking and applying formatting changes <../fortran/README.rst#native-formatter>`_.
* `Checking comments and generating reference pages <../fortran/README.rst#native-documentation>`_.
* `Native frontend library <../fortran/README.rst#frontend-library>`_
  and `performance measurements <../fortran/performance.rst>`_.

Python command-line tool (flint-py)
===================================

* `Python installation <guide.rst#installation>`_.
* `Commands <guide.rst#commands>`_: format, docs, and tag.
* `Formatting rules <guide.rst#formatting-rules>`_: selection, diagnostics,
  previewing edits, and writing changes.
* `Project configuration <guide.rst#project-formatting-configuration>`_:
  flint.toml settings and command-line overrides.
* `Preprocessing <guide.rst#preprocessing>`_: macro expansion and source preservation.

Source documentation with flint-py
==================================

* `Documentation presence checks <guide.rst#documentation-presence-checks>`_.
* `Generating the reference <guide.rst#generating-the-reference>`_:
  source selection, markup formats, and output.
* `Cross-module documentation links <guide.rst#cross-module-documentation-links>`_.
* `Call graph diagrams <guide.rst#call-graph-diagrams>`_.

Python API and internals
========================

* `Development API <guide.rst#development-api>`_: declarations, variables,
  comment associations, and custom checks.
* `Type-bound procedures <guide.rst#type-bound-procedures>`_.
* `Streaming source locations <guide.rst#streaming-source-locations>`_.
* `Shared spacing runner <guide.rst#shared-spacing-runner>`_.
* `Experimental declaration grammar <guide.rst#experimental-declaration-grammar>`_.
* `How it works <guide.rst#how-it-works>`_: scanner, lexer, tokens, and parser.

Scope
=====

Read `Supported scope and limitations <limitations.rst>`_ before relying on
analysis results for a new codebase.
