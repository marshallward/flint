Fast Flint source index
=======================

From the checkout root, ``make -C fortran`` builds the CLI.
On Linux, ``make -C fortran check`` also tests the Python
interface, compares the scanner and lexer against Flint, and checks serial
and parallel CLI results on the bundled fixtures.

For the local MOM6 checkout used in the `performance comparison
<performance.rst>`_, run ``make -C fortran mom6``. This
checks the corpus size, configured statement and unit counts, and Python
parity. It also checks the median configured index time against 100 ms
after warmup. Override ``MAX_MS`` or ``OMP_NUM_THREADS`` (default 6) for
other machines. For different MOM6 revisions use ``project.py --verify``
as shown below, without the fixed counts or timing budget.

Standalone Fortran CLI
----------------------

On Linux, install Make, GNU Fortran with OpenMP and a C compiler.
From the repository root, build and install without Python::

    make
    make install
    export PATH="$HOME/.local/bin:$PATH"
    flint --help
    flint index samples/mom6/src/
    flint outline fortran/
    flint find MOM_debugging_init -C 2 samples/mom6/src/
    flint find 'GV%ke' samples/mom6/src/
    flint find area --json fortran/fixtures/
    flint lexemes fortran/fixtures/demo.f90

``make install`` installs ``~/.local/bin/flint``.
Use ``make uninstall`` to remove it. Override ``PREFIX`` for both
commands to choose another installation prefix, or use ``DESTDIR`` for
package staging. To run directly from the checkout, substitute
``build/fortran/flint`` for ``flint``. The original ``--find``,
``--outline`` and ``--lexemes`` forms retain their summary output.

Paths default to the current directory. Directory searches visit files
in name order, skipping hidden entries and symlinks. They select free-form
``.f90``, ``.f95``, ``.f03``, ``.f08``, ``.f18`` and ``.f23`` files
case-insensitively. Explicit file arguments bypass extension filtering.
Use ``--`` before paths beginning with a dash.

``find`` matches identifiers and ``%``-separated component chains
case-insensitively. For example, ``GV%ke`` matches ``gv % KE`` and
``state%GV%ke`` but not ``GV%keep``. Spaces and Fortran line continuations
between tokens are ignored. The location points to the first matched
identifier; JSON names preserve case and omit intervening whitespace.
Matches are highlighted on terminals
unless ``NO_COLOR`` is set. Use ``-C N`` for context or ``--json`` for
one JSON object per occurrence (path, line, column and original name).
The exit status is 0 for matches, 1 for no matches and 2 for errors.

By default searches cover all conditional branches. To select a build
configuration, use ``--cpp`` or supply ``-D``, ``-U`` or ``-I`` before
the file names::

    flint find print -DDEBUG fortran/fixtures/geometry.F90
    flint index -I samples/mom6/src/framework \
        -I samples/mom6/config_src/memory/dynamic_symmetric samples/mom6/src/

The standalone Fortran preprocessor marks inactive source and preserves
original line and byte positions. It handles nested conditional groups,
``defined``, decimal integer expressions, ``#define``, ``#undef`` and
nested includes. Quoted includes search the including directory first;
angle includes search only the supplied directories. Header definitions
affect subsequent conditions, but header text and macro expansions are
not injected into search results. As in the Python condition evaluator,
empty or nonnumeric object definitions count as one and bare function
macros as zero. Multiline directives are unsupported.

Locations are one-based lines and byte columns. The
scanner table in ``states.inc`` ships with the Fortran sources. After
changing the Python grammar, regenerate it from the repository root::

    python fortran/generate_states.py

Lossless source and liminals
-----------------------------

The native index retains the complete lexeme stream by default. Inspect
the zero-based, half-open byte spans and kinds directly::

    build/fortran/flint --cpp --lexemes fortran/fixtures/geometry.F90

``index_source`` returns the lexeme count in ``counts(4)``. Lexeme ``i``
ends at ``ends(i)`` and begins immediately after the previous lexeme.
``kinds(i)`` records its spelling category; ``inactive_bit`` marks excluded
source without erasing it. Only ``code_token`` enters the active token
index. Disabled lines that cannot be scanned are retained as opaque text.
LF, CRLF, CR, a UTF-8 BOM and a missing final newline are preserved.

In Fortran, token ``i`` and token ``i+1`` share one gap. Get its inclusive
range in the lexeme arrays with::

    call liminal_range(ends(:counts(4)), hi(:counts(1)), i, first, last)

Use gap zero for leading material and gap ``counts(1)`` for trailing
material. A source with no active tokens consists entirely of gap zero.
An empty gap has ``first > last``. The CLI releases the buffers after
processing each file; the library caller controls their lifetime.

Python interface
----------------

Run from the checkout on Linux with Python, gfortran and OpenMP::

    export OMP_NUM_THREADS=6
    python fortran/bulk.py samples/mom6/src --check
    python fortran/project.py samples/mom6/src \
        -I samples/mom6/config_src/memory/dynamic_symmetric --verify
    make -C fortran check
    PYTHONPATH=fortran python

In the shell::

    from fast import Project
    p = Project("samples/mom6/src", ["samples/mom6/config_src/memory/dynamic_symmetric"])
    unit = next(u for u in p.units if u.name.lower() == "initialize_mom")
    hits = list(p.names("MOM_debugging_init", role="call", within=unit))
    print(hits[0].scope)
    print("".join(p.diff(hits, "new_name")))
    decl = next(p.names("param_file", role="declaration", within=unit))
    print(decl.entity.type_tokens)
    print(decl.source.statement(decl.statement).kind)
    refs = list(p.references(decl))
    print([(r.line, r.scope) for r in refs[:3]])
    print("".join(p.rename_diff(decl, "input_params")))
    print([(lx.kind, lx.spelling) for lx in decl.tail])
    assert ''.join(map(str, decl.source.lexemes)).encode() == decl.source.data

``references`` starts at a declared variable, excludes the declaration,
and follows host association and direct explicit USE items, including
aliases. ``rename_diff`` includes the declaration and preserves aliases.
It checks for obvious local declaration and import conflicts. These
previews are partial: wildcard imports, re-exports, caller keyword labels,
implicit declarations, and macro-generated references are not resolved.
Interface bodies, derived type definitions, BLOCK, ASSOCIATE and SELECT
TYPE/RANK regions are skipped where recognized. Review the resulting diff.

The first Project builds a temporary shared library. The benchmark times
fresh indexing, including file reads, after compilation and warmup. Each
index owns a snapshot; rebuild it after changes. The scanner benchmark
alone uses preloaded buffers.

The native pass records source byte spans, statement boundaries, name
hashes, candidate declarations and explicit program unit boundaries.
Python evaluates CPP directives and expands macros when a statement is
requested. Verification compares visible statement text, token values,
kinds and line numbers to the normal Lexer. It also checks that the
candidate filter covers every declaration recognized by Flint.

The index expects UTF-8 and single-line directives in
the main sources. It indexes physical spellings, excluding hidden header
statements and expansion-only tokens. Split identifiers can appear as
separate fragments. Unit ranges are structural approximations, including
interface bodies. Plain ``names`` matching includes nested units and does
not resolve host association, shadowing, component types or imports.
Diff previews operate on selected occurrences and never write files.
