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

From the repository root, build and run without Python::

    make -C fortran
    build/fortran/flint --outline fortran/*.f90
    build/fortran/flint --find MOM_debugging_init samples/mom6/src/core/MOM.F90
    find samples/mom6/src -iname '*.f90' -print0 | xargs -0 build/fortran/flint

The CLI reads raw files, including inactive branches, with no macro or
header expansion. Locations are one-based lines and byte columns. The
scanner table in ``states.inc`` ships with the Fortran sources. After
changing the Python grammar, regenerate it from the repository root::

    python fortran/generate_states.py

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

The index expects UTF-8, LF, no BOM and single-line directives in
the main sources. It indexes physical spellings, excluding hidden header
statements and expansion-only tokens. Split identifiers can appear as
separate fragments. Unit ranges are structural approximations, including
interface bodies. Plain ``names`` matching includes nested units and does
not resolve host association, shadowing, component types or imports.
Diff previews operate on selected occurrences and never write files.
