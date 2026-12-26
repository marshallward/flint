Five-stage completeness review
==============================

Reference: `J3/24-007, 18 December 2023
<https://j3-fortran.org/doc/year/24/24-007.pdf>`_. The initial review
and corpus measurements use ``d3128ec``. The `assignment review
<assignment-review.rst>`_ uses ``d92b76e`` and covers 10.2, including
all 27 numbered constraints and selected prose requirements.

The `declaration review <declaration-review.rst>`_ uses ``b6d6567``
and covers clause 8. Its `worksheet <declaration-constraints.csv>`_
lists all 125 constraints. The checker verifies their order and, with
``--draft``, the section containing each one.

**Current result:** 207 questions across Recognize, Parse, Bind, Infer
and Effects. The probes observed 203 requested answers, found four
missing and contradicted none. Of the 55 declaration questions,
52 are observed. All 73 additional questions about integer expressions,
array bounds, linked providers, sections, expression shapes and sequence
association are observed.
The three missing declaration
answers concern implicit typing and storage offsets. The earlier
``whole-lhs`` gap remains specific to the type-only inquiry.

The most important finding is that **the evidence needed to answer a
question can already exist in another stage**. For example, Flint knows
that ``a`` in ``integer a(*)`` is assumed-size. The generic expression
requirement for ``a=0`` cannot use that attribute to detect C1015.
The statement can have zero recorded Effects gaps. A transformation
must check legality separately.

What is being counted
----------------------

* `Grammar <grammar.csv>`_: 502 distinct numbered syntax rules, including
  three notation rules. The previous structural review recorded 76
  structure, 392 partial, 30 context and one runtime entry in addition
  to those three. See `the grammar definitions <grammar.rst>`_.
* **666 numbered constraints**. Of these, 415 explicitly cite 197
  distinct syntax rules in their headings; 251 have no such heading
  reference. C726 cites three rules. C15100 through C15121
  belong to clause 15. The worksheet below enumerates the constraints;
  it does not assign implementation credit based on a heading.
* `Intrinsic inventory <intrinsics.csv>`_: 498 entries across clauses
  16–18, including specific names, module entities and procedures.
  See `the intrinsic review <semantic-completeness.rst>`_ for the
  argument and result probes.
* **Prose requirements** include finalization on scope exit and rules
  for evaluating operands. The `Effects review <effects-review.rst>`_
  indexes 37 definition events, 32 undefinition events, 15 variable
  definition contexts and four pointer association contexts in 19.6.
  Other prose requirements still need inventories.

These populations overlap. An individual question can involve several
syntax rules, a constraint and multiple paragraphs. Summing them would
give a misleading measure of language coverage.

Evidence and reproduction
-------------------------

Run from the repository root::

    make -j8 review-completeness
    build/test_completeness

The `native witnesses <../tests/completeness.f90>`_ run without samples
or a copy of the draft. The `review table <completeness.csv>`_ records
one narrow question per probe. ``make check-all`` checks the table
against the observed answers. A changed answer, including a newly
implemented one, calls for review of the baseline. Promote a newly
verified case to a required native assertion. ``make check`` already
runs the native controls and checks coverage gaps for missing effects.

To regenerate the full constraint worksheet from a local draft::

    pdftotext -layout 24-007.pdf 24-007.txt
    python tools/completeness.py --draft 24-007.txt --constraints constraints.csv

The `checker <../tools/completeness.py>`_ compares syntax rule identifiers
with the grammar inventory and checks the complete constraint sequence
against the clause ranges. ``heading_rules`` records explicit citations
only. ``related_probes`` can include a check of prerequisite information.
A blank cell means unassessed here. Do not infer missing implementation
from an empty cell.

The implementation judgement applies only to the question in that row:

* ``verified``: a required control checks the stated behavior.
* ``untested``: implementation found, sufficient assertions still needed.
* ``partial``: only some evidence or alternatives are available.
* ``open``: the representation can express the answer; the reviewed
  path does not produce it.
* ``unsupported``: a representation or interface change is needed.
* ``excluded``: intentionally outside Flint's supported scope.

``observed`` and ``missing`` describe the native observation independently.
``contradicted`` means the inquiry produced positive evidence inconsistent
with the reviewed rule. The tests retain these cases so a correction
prompts an explicit baseline update.
For example, a possible definition can be observed while its precise
runtime condition is only partially represented. The first 19 questions
have 13 observed answers and six missing answers. They were selected
to exercise boundaries, so the ratio has no statistical interpretation.

Following evidence through the stages
--------------------------------------

For ``integer a(4),i; i=1; a(i)=1`` the native witness checks the
assignment statement kind, two expression regions, a reference tree,
a data binding **before** inference, scalar integer characteristics,
a declaration link, an index selection, a definition of ``a`` and a read
of ``i``. The declaration link is requested during inference. A successful
typed query alone would not establish the preliminary binding.

For a call with reordered keywords, the witness checks dummy positions
``[2,1]``, a valid interface check and undefinition of only the OUT
actual at entry (19.6.6(15c)). That says nothing about whether the
callee defines the resulting value on every return path.

Two invalid statements exercise different responsibilities. For
``if (1) i=2``, ``expression_requirement%compare`` detects a logical
category conflict (C1007). For a whole assumed-size assignment (C1015),
the same inquiry receives a type fact, while ``is_assumed_size`` resides
on the reference binding. ``requirements.f90`` records a variable
requirement for the left side. ``idx%assignment(s)`` now combines
the binding and the designator structure: ``a(1)=0`` is a different case.
The two probes remain separate to show which inquiry provides the answer.

Implicit effects follow-up
--------------------------

The first review found five missing operations. Each now has a positive
witness. Gaps remain where a more precise answer needs additional facts.

1. **Namelist input** (8.9, 13.11.3, 19.6.7(4); ``gap_io``).
   ``statement_forms.f90`` retains ``x`` in ``namelist /g/ x``.
   ``io_syntax.f90`` treats ``nml=g`` as a non-expression control;
   Effects follows the group to its local or host declarations and
   reports possible definitions for ``read(*,nml=g)``. Omitted and null values
   can preserve state; error and EOF have separate rules in 19.6.6(4).
2. **Defined assignment** (10.2.1.4–5; ``gap_implicit``).
   ``x=1`` with a module ``assignment(=)`` generic now invokes its
   selected specific ``put``. Effects uses the first dummy's interface
   for the destination. The invocation supplies a procedure summary
   edge; actual body effects still need propagation.
3. **Unnecessary operand** (10.1.7(1–2), 19.6.6(2); ``gap_body``).
   In ``y=.true. .or. f(z)`` the body of ``f`` defines its INOUT
   argument. Effects now reports possible implicit undefinition
   of ``z`` at expression completion. The standard's rule applies
   regardless of whether the processor evaluates that reference.
   The current check uses logical AND/OR contexts and dummy permissions.
   Proof of a body write, nonlocal changes and other ways an operand
   can be unnecessary remain open.
4. **Block exit** (7.5.6.3(4), 19.6.6(23); ``gap_control``).
   ``end block`` reports possible finalization of an unsaved local
   ``type(t) x`` and invocation of its scalar finalizer. SAVE and
   declaration initialization exclude persistent objects. Transfers
   out of a block need separate control-flow analysis.
5. **Associated storage** (19.6.6(1); ``gap_alias``).
   With ``integer i; real x; equivalence(i,x)``, defining ``i`` now
   undefines ``x``. The rule covers bare default integer, real and
   logical scalars sharing one numeric storage unit. Same-type overlays,
   selected objects and general storage layouts require different rules.

The declaration review follows these effects back to their source.
Separate ALLOCATABLE now supplies both rank and the attribute needed
for assignment and cleanup effects in the tested cases.
Next extend the review of lifetimes,
storage identity, expression evaluation and I/O. For each operation add
an adjacent case where it must be absent.

Corpus baseline
---------------

The measurements below use ``tools/corpus.py`` at the baseline revision
before adding the review source. The timing is the median of three
``tag --tree --compact`` runs with six OpenMP threads and output discarded.
The semantic counts use a separate ``tag --kind-values`` run.
Unresolved references count reference nodes. Unknown categories count
roots of parsed regions. Neither population counts unsupported statements.

.. csv-table::
   :header: "Input", "Files", "Regions", "Unread", "Unresolved references", "Unknown roots", "Tree ms"

   MOM6,247,240567,0,8072,5543,796
   LAPACK SRC,2133,423734,0,15423,1321,1353
   LFortran main group,8248,285449,51,16242,15980,992
   stdlib src,203,519521,0,9090,7724,1471
   stdlib test,92,69257,0,15330,15143,221
   stdlib example,357,4445,0,829,1079,22
   Flint src,108,27383,0,2623,1165,—

LFortran's four separately configured fixed-form groups are outside
the main row. Flint's own survey reported eight unsupported INCLUDE
statements despite parsing all extracted regions.

The Python timing harness reported the same 24.7 MiB peak RSS for
every input, even tiny fixed-form groups. Linux child peak RSS can
include memory inherited from the launcher before exec. As a separate
check, a temporary small C launcher forked, executed the same compact
tree command and collected ``ru_maxrss`` via ``wait4``. The medians
of three peak readings were 12.7 MiB for MOM6, 7.8 MiB for LAPACK,
9.5 MiB for the main LFortran group and 21.1 MiB for stdlib src.
Use caution with small memory measurements from ``tools/corpus.py``;
the benchmark commands below still use its Python launcher.

With the configured source providers, unresolved references fell to
7,003 in MOM6, 3,982 in stdlib tests and 216 in stdlib examples. The
remaining unknown category counts were 4,331, 3,049 and 292 respectively.
This comparison holds the reporting population fixed. No compiler
module files are used.

Inputs: MOM6 ``a90e165cf``, FMS ``370bbf66``, LAPACK 3.12.0,
LFortran ``b97b238a63`` and generated rank-4 stdlib ``7aee5222``.
Set ``STDLIB`` to the generated tree and run::

    OMP_NUM_THREADS=6 python tools/corpus.py --review --stdlib "$STDLIB" --runs 3
    python tools/corpus.py --semantic --review --stdlib "$STDLIB"
    python tools/corpus.py --semantic --linked --corpus mom6 --corpus stdlib --stdlib "$STDLIB"
