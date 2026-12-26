Declarations: Fortran 2023 clause 8
===================================

Review of ``b6d6567`` against `J3/24-007
<https://j3-fortran.org/doc/year/24/24-007.pdf>`_, printed pages 103–135.
Clause 8 is titled **Attribute declarations and specifications**. It
defines how objects and procedures acquire properties and how those
properties constrain use. A function gets its type, rank and type
parameters from its result. A subroutine has none of those three
properties, although it can have other attributes.

The `constraint worksheet <declaration-constraints.csv>`_ gives a
review question for each of C801–C8125 in draft order. There are 77
syntax rules, R801–R877. The numbered constraints cover only
part of the semantics. For example, the rule for deriving rank from
vector bounds is in 8.5.8.2 paragraph 1.

Run ``make review-completeness``. The 55 new ``decl-`` questions in
the `probe table <completeness.csv>`_ yielded **42 observed, 9 missing
and 4 contradicted**. Thirty distinct numbered constraints have a
related probe. Some probes check only the availability of evidence.
The rest of the worksheet identifies checks for further work. The
`native tests <../tests/completeness.f90>`_ use in-memory Fortran
sources, including separate provider and consumer files.

**After the first implementation pass:** 52 observed, three missing,
zero contradicted. The remaining missing answers concern default and
explicit implicit typing and an EQUIVALENCE offset. These figures
describe the individual questions, not compliance with Clause 8.

Findings that change assignment answers
---------------------------------------

**One valid assignment was rejected.** In Fortran 2023 these two arrays
have the same rank and shape::

    integer, parameter :: n(2) = [2,3]
    integer :: a(n), b(2,3)
    a = b

``decl-vector-name`` originally found rank one for ``a`` and
``decl-vector-copy`` got ``invalid`` with reason ``rank``. The scan
in ``array_specs.f90`` now exposes the candidate vector bounds.
``declared_rank`` resolves a simple name in the declaring scope and
can use a literal extent of the vector to establish rank two. A
separate inquiry reads literal constructor elements for extents with
default lower bounds. ``a=b`` passes and a matrix of shape (3,2)
fails. With ``n(2)=[1+1,3]``, the rank is still two and the shape
comparison remains unknown. General array expressions, symbolic
vector sizes and bounds imported from other files need further work.

**Two prohibited assignments were accepted.** The linked probes use
the equivalent of these two files::

    module m
      integer, protected :: x
      integer n
      parameter (n=2)
    end module

    program p
      use m, only: z=>x, n
      integer y
      y = z       ! permitted
      z = 1       ! prohibited: C859
      n = 1       ! prohibited: named constant
    end program

``decl-protected`` and ``decl-linked-write`` now reject both writes.
The first requires the association path as well as the attribute:
the defining module can update its own variable. The second requires
the same named-constant evidence already available for a local
``PARAMETER`` statement. A renamed import must retain both the
provider's identity and the access restrictions at the use site.

How the evidence travels
------------------------

**Type declarations and separate statements (8.1–8.2, 8.5–8.6).**
The following spellings give the same array characteristics::

    real, allocatable :: a(:)

    real b
    allocatable b(:)

``declarations.f90`` owns the written type and entity lists.
``attribute_objects.f90`` reads separate object lists. Local
``symbols.f90:attach_attributes`` revisits the latter after collecting
names. This handles, for example, POINTER preceding the type declaration.
Typed project capture and procedure interfaces now consult the same
merged local declarations. The interface reader still supplies
dummy-specific characteristics such as VALUE and the full intent.
Binding-only capture retains its separate structural path.

.. list-table::
   :header-rows: 1

   * - Inquiry
     - Observed
     - Remaining problem
   * - Local separate attributes
     - POINTER, ALLOCATABLE, TARGET, PARAMETER and INTENT(IN) reach the tested uses.
     - No general inquiry identifies every specification contributing to an entity.
   * - Dummy interface
     - CONTIGUOUS, assumed shape, IN OUT, OPTIONAL and VALUE survive the tested forms.
     - Eligibility, conflicts and order independence need systematic checks.
   * - Linked array
     - Rank, provider, ALLOCATABLE and potential allocation survive separate declarations.
     - The linked object rank does not supply its full extent vector.
   * - Linked scalar
     - Inline and separate TARGET and PARAMETER survive.
     - The constant attribute alone supplies no initializer value.

The summary deliberately clears ``attributes_known``. A missing bit
there is inconclusive. A consumer that needs evidence of writability
must preserve uncertainty if that evidence is unavailable.

**Combinations and restrictions (8.2, 8.5, 8.6).** The parser retains
two SAVE occurrences (C801), TARGET both inline and separately (C815),
and POINTER together with TARGET (C854 and C866). Each is an invalid
input with useful parse evidence. There is no general declaration
verdict for these conflicts. A check needs to distinguish explicit
specifications from implied attributes and permitted overrides:

* ``integer, dimension(4) :: x, y(2,2)`` declares a vector and a
  matrix. The entity-specific shape overrides the shared one. The
  same principle applies to CODIMENSION and character length.
* Explicit initialization outside common implies SAVE, which may be
  confirmed explicitly. Two explicit SAVE specifications are different.
* CONTIGUOUS applies to array pointers, assumed-shape arrays and
  assumed-rank dummy data objects (C830). An assumed-shape contiguous
  dummy can receive a noncontiguous actual via a temporary.
* INTENT(IN) restricts pointer association for a pointer dummy.
  Assignment through an associated pointer can still define its target.
  The test covers that distinction for ``=``. It does not check every
  association context in 19.6.8.

Scope, entity class and type information are also needed for BIND,
accessibility, procedure attributes, synchronization types and VOLATILE.
For example, the BIND name probe checks the expression requirement;
it does not determine interoperability under clause 18.

**Arrays and coarrays (8.5.6–8.5.8, 8.5.17).** Rank counts array
dimensions. Corank counts codimensions, the separate bracketed bounds
used to identify images. The sum cannot exceed 15 (C822).
``decl-rank-limit`` exposes 14 dimensions and two codimensions on
the same invalid declaration. The two structural inquiries alone give
no combined verdict. Deferred and explicit coshapes are distinguished,
as are assumed shape, implied shape on a named constant, assumed size
and assumed rank in the tested contexts.

``decl-rank-expr`` observes the scalar integer constant requirement
on ``rank(2)``. ``decl-rank`` now observes rank two. Rank zero means
scalar. For positive literal ranks, inference distinguishes deferred
shape on pointers and allocatables from assumed shape on other
eligible dummies. Symbolic rank clauses remain unresolved.

**Automatic objects, constants and initialization (8.3–8.4, 8.5.13,
8.6.7, 8.6.11).** A nondummy object with a type parameter or array
bound depending on a nonconstant specification expression is automatic.
It cannot have SAVE. ``real a(0:n)`` in a procedure can use an integer
dummy ``n``. The bound has a declaration link. A logical bound gives
a category conflict. A specification expression can depend on permitted
entry-time information; a constant expression has stricter rules.

The initializers of inline and separate named constants carry constant
requirements. DATA repetition counts and NULL initialization have
distinct syntax. Proof of constant or restricted expression status,
declaration order, DATA implied-DO expansion, repeated initialization
of overlapping subobjects, pointer target compatibility and full
initializer conformance remain open. A declaration initializer is
distinct from an executable assignment on each entry.

**Lifetime and storage (8.5.16, 8.6.14, 8.10).** At END BLOCK, a
separate SAVE list preserves the listed allocation. Initialization
suppresses finalization of just the initialized declarator in the
tested pair. ``decl-exit`` now sees possible deallocation of an unsaved
local specified by separate ALLOCATABLE. ``statement_effects.f90:block_exit``
uses the resolved object attributes for that decision.

COMMON can supply shape for binding and element access. Repeated lists
for a block concatenate in source order. Named blocks must agree in
size across scopes; blank common may differ. General storage identity
needs ordered storage sequences and offsets, including restrictions
on joining blocks or extending a block before its first unit.
EQUIVALENCE shares storage without converting types. The existing
``overlay`` probe covers bare default integer and real scalars.
``decl-offset`` uses ``equivalence(a(2),x)``: a write of ``a(1)``
must leave ``x`` alone, while a write of ``a(2)`` undefines the
differently typed ``x``. The second event is missing. Unknown layouts
require explicit alias uncertainty.

**Implicit typing and visibility (8.7–8.9).** In a program unit or
interface body the default mapping is integer for I through N and
real otherwise. BLOCK, internal subprograms and module subprograms
inherit the host mapping unless changed. IMPLICIT NONE(TYPE) disables
implicit typing. EXTERNAL imposes a separate interface or declaration
requirement. Flint parses both specifiers and letter ranges but
``decl-default`` and ``decl-map`` find no inferred type for ``i``
under either the default or ``implicit real(i-n)``.

Resolve local declarations, USE and host association before applying
an implicit mapping. An unavailable import can still hide a name.
The BLOCK probes distinguish a shadowing declaration, IMPORT ONLY
and IMPORT NONE. They do not establish all interface and submodule
defaults or ordering restrictions. NAMELIST group members already
reach local I/O effects; group eligibility, prior declarations and
use-associated names need separate checks.

Further work
------------

1. Retain the source locations contributing each attribute to a
   declaration identity for duplicate and conflict checks.
2. Extend PROTECTED checks to initial targets, pointer association
   and more complex designators. Preserve legal writes inside the
   module and its descendants. LFortran's ``protected_stmt_01.f90``
   and ``submodule_62.f90`` provide useful controls.
3. Extend rank inference to symbolic sizes and imported bounds.
   Test unequal vector sizes and combined rank limits.
4. Add declaration validity checks using the collected evidence,
   then extend implicit maps, specification expression analysis and
   storage layout. Keep checks of lifetime and association distinct
   from the syntax of a declaration.

After each change rerun the `five-stage review <completeness.rst>`_
and compare assignment surveys on the same standalone and linked
projects. The `probe table <completeness.csv>`_ records the current baseline.
