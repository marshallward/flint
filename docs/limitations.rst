===============================
Supported scope and limitations
===============================

Flint analyzes the structure of Fortran source code.
It does not validate all Fortran syntax or replace compiler diagnostics.
Its APIs may change as the source model develops.

Source analysis
===============

The native CLI discovers both fixed-form and free-form files (see
`source selection <cli.rst#source-selection>`_). The parser models
program units, declarations, interfaces, and supported executable constructs,
while retaining source spelling, whitespace, and comments.

Expression handling supports particular analysis tasks rather than a complete
Fortran expression AST and type system. Generic-interface inventories do not
select overloads from operand types. Type-bound bindings are represented
structurally; inherited bindings, override compatibility, and dynamic-dispatch
call edges are not resolved.

Documentation references resolve supported local, host, and imported names.
Unknown or ambiguous targets are diagnosed rather than linked to guessed
definitions. Call graphs therefore describe the calls Flint can resolve, not
necessarily every runtime call.

Loop analysis
=============

The native `SIMD report <cli.rst#vectorization-advice>`_ examines one
procedure at a time. Calls, pointer association, storage overlap and
subscripts outside the supported patterns can leave dependencies
unresolved. A favorable subscript pattern cannot establish actual
memory strides. Check compiler diagnostics, final scalar values and
floating-point requirements before changing a loop.

Continued character literals
============================

The native free-form reader also accepts a missing leading ``&`` when
the scanner identifies a continued character literal. This follows GNU
Fortran's extension: indentation before the fragment is skipped. The
physical source retains the original bytes. Flint does not currently
diagnose the missing marker in a language-profile report.

Preprocessing
=============

Object-like and named-argument function-like macros are supported, including
nested expansion. Conditional directives support a limited expression
evaluator, including tested numeric comparisons, logical operations, and
``defined`` expressions.

The native ``flint`` command expands function-like macros in ``#if`` and
``#elif`` conditions. The Python implementation does not. Neither supports
variadic macros, stringification or token pasting in conditions.
``flint macros`` inventories directives across all branches without
evaluating conditions or following includes.

The native `source macro modes <cli.rst#template-macros-and-included-statements>`_
cover two name construction idioms. Neither emulates a complete compiler
preprocessor. ``traditional`` handles adjacency after a nested call at
the top level of a function macro replacement. It does not implement
general text substitution, comment-based joining or substitution inside
quotes. ``paste`` supports identifier and decimal digit joins, without
general C tokenization. Both preserve Fortran ``//`` concatenation.
Stringification, variadic macros and multiple-statement replacements
remain unsupported. The mode does not change conditional evaluation.

`Project navigation <cli.rst#included-procedures>`_ joins whole statements
from project includes. It cannot splice an include into a continued
statement. Missing Fortran INCLUDE files are skipped, so results can be
incomplete when search paths are missing. A missing active CPP include
is a preprocessing error. Navigation and ``tag --types`` use the combined
view. Structural indexing, untyped trees and formatting still operate on
individually selected files.

Formatting
==========

Native formatting requires free-form source. Indentation fixes are opt-in;
indentation checks do not support legacy label-terminated DO loops.
Real-addition grouping and length checks are diagnostic only. The Python
formatter retains its own smaller set of editable rules.

Wrapping operates on single-line statements with supported break points.
Import sorting skips renames and generic specifications. Use
``format.protect`` in ``flint.toml`` for named units that must remain
byte-for-byte intact. Physical
cleanup checks include inactive preprocessor branches. Case conversion,
structural transformations and alignment have additional restrictions
described in the `formatter reference <cli.rst#native-formatter>`_.

The addition rule skips unresolved expressions. It does not infer an
expression's type from its assignment target. The `native formatter
<cli.rst#native-formatter>`_ can use declarations from other
selected files. The `Python formatter <../python/docs/guide.rst#commands>`_ uses local
type evidence.

Documentation generation
========================

Both tools write reStructuredText. The native command exports DOT or D2
graphs. The Python tool exports DOT and can render SVG with Graphviz.
Website rendering, navigation and staging referenced images belong to
the caller.

The Doxygen frontend translates a supported subset, not all Doxygen syntax.
Unsupported commands and unclosed math/code delimiters fail conversion.
Site-wide reference and citation roles require a resolver such as Sphinx.

Documentation checks assess the presence of explicit descriptions under a
defined policy; they do not assess prose quality or function-result
descriptions. See the
`native documentation options <cli.rst#native-documentation>`_
and `Python check policy <../python/docs/guide.rst#documentation-presence-checks>`_.

Back to the `documentation index <index.rst>`_.
