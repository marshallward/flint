Flint 0.3: source analysis for Fortran developers
=================================================

The goal for 0.3 is to help people understand, maintain and improve
Fortran programs using the information Flint can already extract from
source. Flint's independent frontend supports five areas of work.
The questions below illustrate the direction; they are not a release
checklist.

Source preservation and formatting
    Can I apply a project's formatting conventions and review a small
    diff that preserves comments, directives and unrelated source?

Project navigation and documentation
    Where is this name defined, who uses it, and how do I follow it
    through a module rename to the relevant documentation?

Semantic inspection
    What are the type, kind, rank and shape of this expression? Which
    declarations and language rules led Flint to that answer?

Dependency visualization
    Can I follow the calls or data dependencies relevant to one
    procedure or variable without reading a graph of the entire project?

Diagnostics and optimization advice
    Which statements deserve attention, what evidence supports each
    finding, and what should I check before changing the code?

Formatting priorities
---------------------

Keep the existing ``flint format`` workflow: report findings by default,
preview a patch with ``--diff`` and change files only with ``--write``.
Each rule should work independently with ``--only``, ``--skip`` and
``flint.toml``. A project should be able to require a diagnostic while
withholding permission to apply its fix.

Start with whitespace cleanup and blank lines, then indentation,
continuations, alignment, spacing, capitalization, line splitting,
syntactic normalization and source organization. Use
`fformat <https://github.com/jacobwilliams/fformat>`_,
`fprettify <https://github.com/pseewald/fprettify>`_ and
`Codee Formatter <https://docs.codee.com/formatter/introduction>`_
as references for available options. Check preservation and second-pass
stability as each feature lands. Fypp-specific formatting is deferred.

Choosing work
-------------

Start with a question that arises while maintaining real Fortran code.
Use the existing frontend where possible. When an answer needs more
syntax or semantic information, add a focused inquiry that other
frontend clients can reuse. Show the source evidence and make
uncertainty visible.

The `HLFIR experiment <hlfir.rst>`_ remains an independent demonstration
of the frontend. Neither compiler integration nor general interprocedural
analysis is a prerequisite for 0.3.
