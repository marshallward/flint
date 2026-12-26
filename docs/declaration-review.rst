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
and 4 contradicted**. Thirty distinct numbered constraints had a
related probe. Some probes check only the availability of evidence.
The rest of the worksheet identifies checks for further work. The
`native tests <../tests/completeness.f90>`_ use in-memory Fortran
sources, including separate provider and consumer files.

**After the first implementation pass:** 52 observed, three missing,
zero contradicted. The three gaps concerned default and explicit
implicit typing and an EQUIVALENCE offset.

**After the declaration and Effects pass:** all 55 original questions
are observed. The expanded suite has related probes for 43 of the 125
numbered constraints. These figures describe the individual questions;
they do not establish compliance with Clause 8.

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
fails. With ``n(2)=[1+1,3]``, the original shape comparison remained
unknown. The later arithmetic inquiry below resolves both extents.

Array bounds and sequence association
-------------------------------------

The follow-up to ``1dc9aca`` adds 14 questions. All are observed.
The additional C832 cases bring the number of Clause 8 constraints
with related probes to 31. Consider these declarations::

    integer, parameter :: lo(2) = [0,-1], hi(2) = [1,1]
    integer :: a(lo:hi), b(2,3), c(3,2)

* **Rank** (8.5.8.2 paragraph 1): two elements in each vector give
  rank two. C832 requires both vectors to have the same size. If
  known sizes disagree Flint withholds rank. The ``array`` inquiry
  also reports C832.
* **Shape** (paragraphs 2–4): the ranges are ``0:1`` and ``-1:1``.
  Their extents are two and three. ``a=b`` conforms and ``a=c``
  fails despite the equal element counts. A scalar bound applies in
  every dimension. A reversed range contributes a zero extent.
* **Sequence association** (15.5.2.12 paragraphs 3 and 6): for a
  dummy ``integer x(3)``, ``a(1,0)`` supplies exactly three elements:
  itself, ``a(0,1)`` and ``a(1,1)``. Starting at ``a(0,1)`` supplies
  only two. The first subscript varies fastest. The same extent
  inquiry counts the elements required by a vector-bounded dummy.

The local name index retains the right side of both inline and
separate PARAMETER definitions. A bound vector declared ``n(k)``
can use a literal named constant ``k`` in its declaring scope.
``n(*)=[2,3]`` takes its extent from the constructor (8.5.8.6
paragraph 3). For assumed shape, an empty lower-bound vector
declares a scalar (8.5.8.3 paragraph 2). An ordinary dummy with
``rank(k)`` and ``k=2`` has assumed shape (8.5.17 paragraph 2).

The initial checks followed simple names and integer literals.
A runtime lower bound can
leave shape conformance unknown even when rank is established.

Across 329,225 standalone external assignment candidates, 196
answers changed from unknown shape to valid: 31 in MOM6, 105 in
LFortran and 60 in generated stdlib. LAPACK was unchanged. In the
separate linked survey, 31 MOM6, 651 stdlib test and 13 stdlib
example assignments changed the same way. The surveys overlap.
For example, ``MOM_hor_bnd_diffusion.F90`` declares ``nk=2`` as a
parameter, uses ``dimension(nk)`` and assigns a two-element
constructor to ``h_L``. These observations measure the implemented
checks, not independent proof of correctness.

Resolved bounds, sections and expressions
-----------------------------------------

The follow-up to ``fa288cc`` adds 24 observed questions. There are
now related probes for 32 distinct Clause 8 constraints. The typed
``idx%array(s,k)`` inquiry combines rank, corank and separate attributes
and reports a detected violation of C822, C827, C828, C832, C839,
C863 or C864. It checks the rank range against Flint's limit of 15.
Zero in the constraint field leaves other requirements open.

The shared declaration inquiry follows integer parameters, grouping,
signs and bounded addition, subtraction, multiplication and division.
Source summaries carry resolved values and extents through USE,
including renames. Some expressions need a project link before their
operands are available.

For ``integer a(0:9,4)``, the section ``a(::2,4:1:-2)`` has shape
``[5,2]``. Subclause 9.5.3.4.2 defines the omitted endpoints, prohibits
zero stride and specifies both traversal directions. Only selected
indices need be in bounds. A repeated index in a vector constructor
can supply a value twice, but prevents definition (9.5.3.4.3 paragraph 3).
Unknown indices generally leave definability unresolved.

Elemental operations apply scalar expansion (10.1.10 paragraph 2).
The probes check a mismatch inside a sum, the shape of ABS applied
to an array expression, SUM with a known DIM and RESHAPE with a
literal shape vector. A mismatch on one axis remains detectable when
another axis has runtime extent.

Integer values and runtime sections
------------------------------------

The follow-up to ``388ff53`` adds 17 questions. The integer evaluator
supports powers, integer division toward zero, ABS, MIN, MAX, DIM,
SIGN, MOD and MODULO. For example, ``mod(-7,3)`` is −1 whereas
``modulo(-7,3)`` is 2. SIZE can return a single extent or a total
element count. LBOUND and UBOUND with DIM return 1 and 0 respectively
for an empty dimension, regardless of the written lower bound.
These are selected value rules. Proving that an entire expression is
a constant expression (10.1.12) or a valid specification expression
(10.1.11) requires additional checks.

The linked tests supply four sources. Two export different values
under the same name. A third module uses both::

    use rows, only: r => n
    use cols, only: c => n
    integer, parameter :: width=max(r,c)+1, sz(2)=[r,c]
    integer grid(0:r-1,c), vec(width), matrix(sz)

With ``r=2`` and ``c=3``, both matrices have shape ``[2,3]`` and
``vec`` has four elements. The consumer declares its own ``r`` and
``c``. Under 14.2.2 the provider's USE associations determine the
values used in its declarations. An unavailable import in the provider
leaves a dependent extent unknown even if the consumer declares a
matching name. The summary stores selected unresolved operations and
their operand spellings; the link supplies the declarations.

Subclause 9.5.3.4.2 also permits reasoning about sections without
knowing their absolute position. For stable local integers ``i`` and
``j``, ``a(i-1:i+5:2)`` has four elements. The sections ``a(i:j:2)``
and ``b(i+1:j+1:2)`` have equal lengths, including when both are
empty. By contrast, ``a(i:j)`` and ``b(i:j+1)`` could both be empty
or could differ in length. Flint leaves that comparison unknown.
These conclusions concern shape; the runtime indices still need to
be in bounds whenever elements are selected.

The next 18 questions extend this review in three directions:

* Subclause 7.8 defines the sequence of constructor elements. A
  two-by-three matrix contributes six elements to ``[a,1]``.
  ``[(a(i),i=100,1,-2)]`` contributes fifty even when no element
  value is known. For small integer vectors Flint also evaluates
  nested implied DOs, element references, sections, arithmetic and
  selected intrinsic calls. In ``reshape(a,v)``, a known ``v=[2,3]``
  establishes the result shape and a requirement for six source
  elements when PAD is absent (16.9.175).
* Under 10.1.11 paragraphs 4 and 5 a specification function must be
  pure, nonintrinsic and neither internal nor a statement function.
  It cannot have a dummy procedure argument. Evaluation cannot
  invoke a procedure defined by the enclosing subprogram, even
  indirectly. The probes use a pure module function whose sole
  assignment is ``w=n+2*pad``. With actuals 3 and 2 it supplies an
  automatic array extent of seven. The same call cannot supply a
  named constant under 10.1.12 paragraph 1. An ordinary expression
  can still have a known value, even for an internal function.
* Under 9.5.3.4.2 the stride must be nonzero. A shared stable stride
  such as ``k+1`` preserves equal trip counts for equally shifted
  endpoints, including descending and empty sections. Different
  stride variables or a VOLATILE stride leave the comparison unknown.

Definition restrictions
-----------------------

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
     - Some expressions depend on runtime data or unsupported operations.
   * - Linked scalar
     - Inline and separate TARGET and PARAMETER survive.
     - Only selected integer initializers supply bound values.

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
no combined verdict. ``idx%array`` combines them for C822.
Deferred and explicit coshapes are distinguished,
as are assumed shape, implied shape on a named constant, assumed size
and assumed rank in the tested contexts.

``decl-rank-expr`` observes the scalar integer constant requirement
on ``rank(2)``. ``decl-rank`` now observes rank two. Rank zero means
scalar. For positive literal ranks, inference distinguishes deferred
shape on pointers and allocatables from assumed shape on other
eligible dummies. A named constant with a literal value also works;
general rank expressions remain unresolved.

**Automatic objects, constants and initialization (8.3–8.4, 8.5.13,
8.6.7, 8.6.11).** A nondummy object with a type parameter or array
bound depending on a nonconstant specification expression is automatic.
It cannot have SAVE. ``real a(0:n)`` in a procedure can use an integer
dummy ``n``. The bound has a declaration link. A logical bound gives
a category conflict. A specification expression can depend on permitted
entry-time information; a constant expression has stricter rules.

``idx%attributes`` classifies effective bounds, character lengths and
explicit derived type parameters using the declaring scope. The tests
cover separate DIMENSION, declarator overrides, integer arithmetic,
named constants and a host variable used in a BLOCK. Deferred shape
and deferred length alone do not make an allocatable automatic.
Under 10.1.12 paragraph 1(6), ``kind(n)`` can be constant even for
a dummy variable. ``size(a)`` depends on runtime information for an
assumed-shape dummy, including a selected literal dimension. ``len``
of an assumed-length character dummy also depends on entry information.
The checks follow value operands through nested ABS, MIN, MAX, MOD and
MODULO references after checking intrinsic visibility and argument
association. For example, ``min(2,kind(n))`` can be constant while
``max(1,size(a,dim=2)-abs(n))`` depends on runtime values.
Unresolved names, general procedure calls and more complex inquiries
can leave automatic status unknown. Establishing the value of an
expression alone does not establish that it is a constant expression.

C814 prohibits SAVE on an automatic object, including SAVE implied by
initialization. C862 also prohibits explicit specification. Under
8.6.14 paragraph 1 a SAVE statement without a list applies only to
eligible entities. ``auto-cleanup`` checks that END BLOCK retains
possible finalization for an automatic array while preserving its
fixed-size sibling.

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
local specified by separate ALLOCATABLE. ``local_lifetimes.f90`` combines
the resolved attributes, declaration sites and interface evidence once
per queried scope. ``statement_effects.f90:scope_events`` reuses those
facts at entry and exit.

COMMON can supply shape for binding and element access. Repeated lists
for a block concatenate in source order. C8122 concerns repetition of
a member, so repeating the block name alone is allowed. ``SAVE /buf/``
confers SAVE on every member (8.5.16 paragraph 3). BIND for the block
implies SAVE (8.5.5 paragraph 3). A main program, module or submodule
also confers SAVE by scope (8.5.16 paragraph 4). A SAVE list naming a
member directly violates C862. This includes members brought into the
block by equivalence association (8.10.2.2 paragraph 1).

Subclause 8.10.1.2 paragraph 2 propagates SAVE through equivalence
sets. For ``equivalence(a(1),b),(a(3),c)``, ``save c`` preserves
the array and ``b``. A write to ``a(1)`` still concerns a different
storage unit from ``a(3)``. Flint therefore tracks persistence by
declaration and position by storage unit. A connection between two
different common blocks (8.10.3 paragraph 1) leaves the membership
incomplete and prevents propagation across that connection.

The `storage inquiry <frontend.rst#storage-sequences>`_ measures local
positions and compares supplied typed units. Named blocks must agree in
size across scopes; blank common may differ (8.10.2.5 paragraph 1).
The SAVE comparison excludes implicit SAVE in main programs, modules
and submodules (8.5.16 paragraph 4). Binding labels use lowercase
defaults and case-sensitive literal NAME values with outer blanks
discarded (18.9.1 paragraph 3 and 18.9.2 paragraph 2). Overlapping
runs are checked for different unit classes and TARGET requirements
under 8.10.2.4. Member names and array boundaries can differ.

Under 19.5.3.2 paragraph 2, default complex and double precision real
occupy two numeric units each. Arrays repeat their element sequences.
Local numeric and character SEQUENCE types contribute their ultimate
components. EQUIVALENCE imposes relative positions on declarations,
including literal element and substring offsets. A contradictory
position or a leading COMMON extension (8.10.3 paragraph 3) prevents
use of the affected coordinates. Processor-specific layouts, pointers,
mixed SEQUENCE types and unknown bounds can leave positions open.

EQUIVALENCE shares storage without converting types. The existing
``overlay`` probe covers bare default integer and real scalars.
``decl-offset`` uses ``equivalence(a(2),x)``: a write of ``a(1)``
must leave ``x`` alone, while a write of ``a(2)`` undefines the
differently typed ``x``. Both cases now pass. Unknown layouts
require explicit alias uncertainty.

**Implicit typing and visibility (8.7–8.9).** In a program unit or
interface body the default mapping is integer for I through N and
real otherwise. BLOCK, internal subprograms and module subprograms
inherit the host mapping unless changed. IMPLICIT NONE(TYPE) disables
implicit typing. EXTERNAL imposes a separate interface or declaration
requirement. ``decl-default`` and ``decl-map`` now establish integer
under the default and real under ``implicit real(i-n)``. The initial
implementation requires evidence from a bare assignment in the same
scope. It withholds the fallback for unrestricted USE, unexpanded
INCLUDE, unresolved explicit imports and conflicting mappings. No
declaration token is synthesized. Read-only implicit entities, implicit
dummy interfaces and derived type mappings remain open.

Resolve local declarations, USE and host association before applying
an implicit mapping. An unavailable import can still hide a name.
The BLOCK probes distinguish a shadowing declaration, IMPORT ONLY
and IMPORT NONE. They do not establish all interface and submodule
defaults or ordering restrictions. NAMELIST group members already
reach local I/O effects; group eligibility, prior declarations and
use-associated names need separate checks.

Declaration identity and lifetime
---------------------------------

The `attribute inquiry <frontend.rst#attribute-evidence>`_ connects
separate specifications to local declaration tokens. It checks selected
requirements of C801, C807, C808, C811, C814, C815, C854, C858, C861,
C862, C866, C893, C8110, C8112, C8122 and C8123. Explicit initialization
outside common implies SAVE under 8.4 paragraph 3.
DATA initialization of a component can save the whole named variable
(8.6.7 paragraph 4). END BLOCK now uses this same evidence to decide
which local objects need cleanup.

Subclause 15.6.2.5 paragraph 3 supplies another source of identity.
For R1541 the linker searches the containing unit and its ancestors
for a module procedure interface body. A declared dummy or function
result retains the provider's object slot and attributes, including
INTENT(IN). Other interface-local declarations are private to that
body. This resolves the inherited dummy example in the
`architecture review <architecture.rst>`_. A missing ancestor still
leaves the interface unknown.

The storage tests exercise array element order, nonunit lower bounds,
both directions of a scalar/element association and a runtime index.
The numeric-unit cases use 19.5.3.2 paragraph 2(1) and 19.6.6
paragraph 1(1). They retain the alias gap for unmodeled effects.

Deferred declaration questions
------------------------------

The declaration-derived Effects pass ends here. These questions are
independent of building structural control flow. Revisit them when a
concrete inquiry or transformation needs the additional evidence.

1. Extend automatic object checks to more specification expressions,
   cover additional COMMON layouts and retain storage evidence for
   entities without an explicit type declaration and in BLOCK DATA.
2. Extend PROTECTED checks to initial targets, pointer association
   and more complex designators. Preserve legal writes inside the
   module and its descendants. LFortran's ``protected_stmt_01.f90``
   and ``submodule_62.f90`` provide useful controls.
3. Extend evaluation to multidimensional constant arrays, masked
   reductions and more specification functions. Check additional
   relationships between distinct runtime strides.
4. Add declaration validity checks using the collected evidence,
   then extend implicit maps, specification expression analysis and
   storage layout. Keep checks of lifetime and association distinct
   from the syntax of a declaration.

The `probe table <completeness.csv>`_ records the current baseline for
the `five-stage review <completeness.rst>`_.
