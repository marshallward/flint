===================
Flint documentation
===================

Start with `installation <../README.rst#build-and-install>`_ and
`a worked example <../README.rst#try-it-on-the-included-example>`_.
See the `vision for Flint 0.3 <vision-0.3.rst>`_ for development priorities.

Native command-line tool (flint)
================================

* `Walkthrough: Which time-stepping scheme does MOM6 use? <tracing-a-call.rst>`_
  Follow a call across modules and trace a runtime switch back to its default.
* `Installing and selecting a compiler <cli.rst#standalone-fortran-cli>`_
  and `shell completion <cli.rst#tab-completion>`_.
* `Finding names <cli.rst#finding-names>`_,
  `reading an outline <cli.rst#reading-an-outline>`_ and
  `project statistics <cli.rst#project-statistics>`_.
* `Call trees, type hierarchies and references <cli.rst#project-navigation>`_
  and `CPP macro inventory <cli.rst#macro-inventory>`_.
* `Compilation dependencies and Makefile generation <cli.rst#compilation-dependencies>`_.
* `Module coupling <cli.rst#module-coupling>`_.
* `Procedure complexity <cli.rst#procedure-complexity>`_.
* `Control-flow graphs <cli.rst#control-flow-graphs>`_.
* `Data dependencies <cli.rst#data-dependencies>`_ and
  `loop-carried dependencies <cli.rst#loop-carried-dependencies>`_.
* `Symbols, imports, procedures and effects <cli.rst#semantic-reports>`_.
* `Selecting files and preprocessor branches <cli.rst#source-selection>`_.
* `Statement tags <cli.rst#statement-tags-and-declaration-spans>`_ and
  `expression regions <cli.rst#expression-regions>`_.
* `Grammar inventory and language profiles <grammar.rst>`_.
* `Expression trees <cli.rst#expression-trees>`_ and the
  `expression grammar <expression-grammar.rst>`_.
* `Checking and applying formatting changes <cli.rst#native-formatter>`_.
* `Checking comments and generating reference pages <cli.rst#native-documentation>`_.
* `Native frontend library <frontend.rst>`_
  and `performance measurements <performance.rst>`_.
* `Experiment: lowering a numerical kernel to HLFIR <hlfir.rst>`_.

Python command-line tool (flint-py)
===================================

* `Python installation <../python/docs/guide.rst#installation>`_.
* `Commands <../python/docs/guide.rst#commands>`_: format, docs, and tag.
* `Formatting rules <../python/docs/guide.rst#formatting-rules>`_: selection, diagnostics,
  previewing edits, and writing changes.
* `Project configuration <../python/docs/guide.rst#project-formatting-configuration>`_:
  flint.toml settings and command-line overrides.
* `Preprocessing <../python/docs/guide.rst#preprocessing>`_: macro expansion and source preservation.

Source documentation with flint-py
==================================

* `Documentation presence checks <../python/docs/guide.rst#documentation-presence-checks>`_.
* `Generating the reference <../python/docs/guide.rst#generating-the-reference>`_:
  source selection, markup formats, and output.
* `Cross-module documentation links <../python/docs/guide.rst#cross-module-documentation-links>`_.
* `Call graph diagrams <../python/docs/guide.rst#call-graph-diagrams>`_.

Python API and internals
========================

* `Development API <../python/docs/guide.rst#development-api>`_: declarations, variables,
  comment associations, and custom checks.
* `Type-bound procedures <../python/docs/guide.rst#type-bound-procedures>`_.
* `Streaming source locations <../python/docs/guide.rst#streaming-source-locations>`_.
* `Shared spacing runner <../python/docs/guide.rst#shared-spacing-runner>`_.
* `Experimental declaration grammar <../python/docs/guide.rst#experimental-declaration-grammar>`_.
* `How it works <../python/docs/guide.rst#how-it-works>`_: scanner, lexer, tokens, and parser.

Scope
=====

Read `Supported scope and limitations <limitations.rst>`_ before relying on
analysis results for a new codebase.

Maintenance
===========

* `Architecture review <architecture.rst>`_: stage boundaries, ownership,
  shared semantic decisions and remaining sources of coupling.
* `Five-stage completeness review <completeness.rst>`_: Fortran 2023
  requirements, executable evidence, missing answers and corpus baselines.
* `Tracing a decision through Flint <grammar.rst#tracing-a-decision-through-flint>`_:
  use Flint on its own source to follow name lookup and result inference.
* `Semantic completeness review <semantic-completeness.rst>`_: standard
  procedures, intrinsic modules and remaining semantic checks.
* `Native frontend review <semantic-review.rst>`_: expression types,
  project bindings and scope.
* `Effects review <effects-review.rst>`_: Fortran definition contexts,
  storage identity, procedure effects and MOM6 measurements.
* `Dependency analysis review <dependency-review.rst>`_: interpreting
  loop results, correctness checks, architecture and remaining limits.
* `Releasing Flint <releasing.rst>`_: tag the source, verify the builds
  and publish to GitHub and PyPI.
