Effects: architecture and Fortran 2023 review
=============================================

Baseline: Flint ``25bbe0c`` and `J3/24-007, 18 December 2023
<https://j3-fortran.org/doc/year/24/24-007.pdf>`_. Section and item
numbers refer to that working draft. This is a design review. The
proposed design below describes the review baseline. See the
`native inquiry documentation <frontend.rst#statement-effects>`_ for
the current implementation and its limits.

Start with one statement and its enclosing context. Answer **what
state could change, under what conditions, and what evidence supports
that answer?** Build effects while the expression trees, bindings,
selectors and interfaces are available. Keep the current occurrence
reports. Leave reaching definitions, liveness, loop independence and
transformation safety to subsequent analyses.

Three questions about the same source
--------------------------------------

Save this program as ``probe.f90``::

    program probe
      integer, target :: x
      integer, pointer :: p
      integer :: y
      p => x
      x = 1
      p = 2
      y = x
    end program

Run ``build/flint tag --dependencies probe.f90``. At this revision the
last line reports ``value:x@#6``.

* **Access:** statement 7 has a write occurrence spelled ``p``. The
  last explicit write bound as ``x`` is statement 6.
* **Effect:** statement 5 changes the association of ``p``. Statement 7
  defines its target. A statement-local inquiry can identify the
  indirection even without knowing the target.
* **Data flow:** tracking the association across statements shows that
  statement 7 supplies the value read at statement 8. A consumer without
  that proof must allow an intervening write.

The distinction matters even without aliasing. ``call take(x)`` with
ordinary scalar ``integer, intent(out) :: t`` makes the incoming value
of ``x`` undefined on invocation. An empty ``take`` can return with it
still undefined. Neither a write label nor a valid argument check
establishes a defined result.

What Flint already provides
---------------------------

These cases were checked with ``tag --dependencies --json`` on a small
source accepted by GNU Fortran in Fortran 2018 mode. All reported
``expression_coverage: complete``. The last column describes work for
Effects.

.. list-table::
   :header-rows: 1

   * - Source
     - Current occurrence report
     - Additional evidence needed
   * - ``a(i)=b(j)+x``
     - Write ``a``; read ``i``, ``b``, ``j``, ``x``.
     - Record selected elements and selector computations separately.
   * - ``if (i>0) a(i)=0``
     - Condition read and ordinary assignment accesses.
     - The guard controls the LHS selector as well as the definition.
   * - ``where(a>0) a=b``
     - Read the condition and ``b``; write ``a``.
     - Only selected elements are defined. Preserve the mask.
   * - ``nullify(p)``
     - Write ``p`` with role ``nullify``.
     - Disassociate the pointer. Its former target can remain defined.
   * - ``write(buf,*,iostat=ios) x``
     - Unknown unit access, write ``ios``, read ``x``.
     - A character internal file receives records. Handle failure separately.
   * - ``read(*,nml=g,iostat=ios)`` with ``namelist /g/ x``
     - Only ``ios`` appears.
     - Expand group membership or flag missing effects on members.
   * - ``call take(x)``
     - Argument with reason ``argument_effect``.
     - Use the selected dummy's attributes and invocation rules.
   * - ``x=size(a)``
     - Call and argument, no unresolved reason for ``a``.
     - Inquire about shape. No element value is required for this array name.

Reuse and boundaries
~~~~~~~~~~~~~~~~~~~~

* ``regions.f90`` with ``access=.true.`` retains callees, actuals,
  destinations, controls and implied DOs. ``io_syntax.f90`` distinguishes
  input and output ID roles but excludes ``NML=`` from expressions.
  Group membership belongs in declaration summaries and statement
  syntax. Recovering it by scanning text in Effects would duplicate parsing.
* ``access.f90:root_access`` and ``classify_access`` propagate context
  through the tree. Reuse them for syntactic roles. Use
  ``tree%binding_part``, ``tree%component_parent`` and image selector
  structure before ``statement_access%append`` flattens names.
  Flattening loses section bounds, grouping, keyword wrappers and
  some part selectors, including complex parts. A base occurrence alone
  does not imply reading the entire object.
* ``statement_access%append`` and ``dependency_kind`` support reports.
  ``simple`` and ``writer_table%connect`` implement a lexical shortcut
  keyed by declaration token. Keep ``previous_write`` explicitly lexical.
  Never treat ``reason==0`` as proof of known effects. Intrinsic arguments
  can have no unresolved reason while needing dedicated state rules.
* ``semantic_index%effects`` already names the low-level access
  classifier. Preserve that API. ``%dependencies`` reuses buffers
  through ``dependency_cursor``. Factor out its per-region preparation
  so access and effect consumers can share the same facts.
* ``%infer`` invokes ``%call_binding`` for a simple callee. The latter
  parses a temporary CALL tree and infers arguments for dispatch and
  validation. The region loop also analyzes each actual. Request the
  map during the existing callee inquiry and retain it for that statement.
  Avoid a third pass. Do not align argument regions by ordinal when
  alternate returns or missing syntax break correspondence.

Language inventory
------------------

A definition context constrains what may appear in the source. An event
can change an object's state during execution. Definition status is a
property at a program point. A constraint can apply even when a statement
never runs. Definition can redefine a defined variable; undefinition is
a separate event.

Definition and pointer association contexts
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

This checklist covers 19.6.7 paragraph 1 and 19.6.8. Each item needs
a positive case and a restricted, absent or conditional case.

.. list-table::
   :header-rows: 1

   * - 19.6.7 item
     - Context
     - Required distinction
   * - 1
     - Assignment variable
     - Intrinsic, defined, masked, whole or selected object.
   * - 2
     - DO and I/O implied DO variables
     - Control variable versus bounds and step; identify its scope.
   * - 3–4
     - READ input item or namelist member
     - Transferred items, null values, errors and pending input.
   * - 5
     - Internal file of WRITE
     - Character storage versus external unit number.
   * - 6
     - SIZE= or IOMSG=
     - Completion versus exceptional conditions.
   * - 7
     - INQUIRE specifiers except FILE=, ID= and UNIT=
     - Inquiry outputs versus inputs; include IOLENGTH=.
   * - 8
     - OPEN NEWUNIT=
     - Success defines it; error leaves its value unchanged (12.5.6.13).
   * - 9
     - Allocate-object, ERRMSG=, NOTIFY=, STAT=
     - Separate allocation, status, error message and notification state.
   * - 10
     - Actual for explicit nonpointer OUT or INOUT dummy
     - Check definability independently of the body and runtime presence.
   * - 11
     - Variable selector of ASSOCIATE, CHANGE TEAM, SELECT RANK or SELECT TYPE
     - Follow a definition context of the associate or a subobject back
       to the selector. An expression temporary need not denote a variable.
   * - 12–13
     - EVENT POST/WAIT and LOCK/UNLOCK variables
     - Synchronization, success and image state.
   * - 14–15
     - ACQUIRED_LOCK= and FORM TEAM team variable
     - Distinguish the reported outcome from the lock or team transition.

Paragraph 2 requires a function reference in a definition context to
return a pointer associated with a definable target. Retain both the
invocation and the target effect. For 19.6.8 handle all four contexts:
NULLIFY objects, data or procedure pointer assignment destinations,
pointer objects in ALLOCATE/DEALLOCATE, and actuals corresponding to
pointer OUT or INOUT dummies. Altering association differs from defining
the target through a pointer.

Definition and undefinition events
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Use 19.6.1–4 for initial and aggregate state. Zero-sized arrays and
zero-length strings are always defined. DATA, declaration initialization,
saved default-initialized components, initial pointer associations and
external initialization of BIND entities can supply initial facts.
Initialization is not an executable write on every entry. An array
requires all elements, a derived scalar all nonpointer components, and
a character or complex scalar all its subobjects to be defined. An
undefined aggregate need not have every part undefined.

These groups cover the numbered events in **19.6.5** (D) and
**19.6.6** (U). They index rules to test, not implemented coverage.

.. list-table::
   :header-rows: 1

   * - D items
     - U items
     - Trigger and consequences
   * - 1–2
     - 2
     - Assignment, masks and FORALL; separately handle function references
       whose evaluation is unnecessary (10.1.7).
   * - 3, 5, 7–11, 29
     - 4–8, 14, 19
     - Transfer, internal records, implied DO, status, inquiry and OPEN.
       Distinguish initiation, completion, error, EOF and EOR.
   * - 4, 25–26
     - 17–18
     - DO controls, concurrent indices, LOCAL_INIT and iteration lifetime.
       Track termination effects separately from the loop body.
   * - 6, 21, 23–24, 28
     - 3, 15, 23–24
     - Procedure and BLOCK entry/exit, dummy and result state, default
       initialization, saved state and addresses outliving their owners.
   * - 12–15
     - 1, 9
     - Storage association: total or partial overlap, types and storage
       sequences determine which other objects change status.
   * - 16–20, 22
     - 10–13, 16, 20–22, 27
     - Status and error variables, allocation, deallocation, MOVE_ALLOC,
       pointer association, target state and C addresses.
   * - 27
     - 26
     - VOLATILE permits change outside the program's explicit operations.
   * - 30–37
     - 25, 28–32
     - Locks, events, teams, notifications, image failure, cross-image
       assignment of special types, collectives and atomics.

Rules that change the implementation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

**9 and 19.1–5: identity and storage.** A designator can select an
element, strided or vector section, substring, complex part, component,
or another image. Preserve each selector in order. Pointer assignment
can remap bounds. Allocation, pointer association and target definition
are independent. Under 19.5.2.3–6 deallocation through one pointer can
disassociate it and leave other pointers with undefined association.
Track COMMON and EQUIVALENCE by their storage sequences (19.5.3).
Construct entities, dummy arguments, host and USE association can give
different spellings to related storage. Check the lifetime of the
particular procedure invocation, block or iteration.

**10: evaluation and assignment.** Under 10.2.1.3, preserve the required
effect of evaluating the RHS and LHS selectors before the assignment
defines the variable. ``a(2:n)=a(1:n-1)`` cannot be interpreted as an
arbitrary forward element loop. Whole allocatable assignment can
reallocate; an array section is different. Derived assignment may invoke
defined component assignments and finalization (7.5.6.3). A defined
assignment (10.2.1.4–5) is a procedure reference and can leave parts
undefined. Distinguish pointer assignment (10.2.2), WHERE (10.2.3)
and FORALL (10.2.4). A nonelemental function inside WHERE need not
share the element mask of the assignment.

Preserve grouping and operand order as written without inventing a
runtime evaluation order. Conditional expressions choose one arm
(10.1.4 paragraph 6). Logical operators give no general short-circuit
guarantee. Under 10.1.7 paragraph 2, when a function reference need not
be evaluated, entities it would have defined become undefined at
expression completion even if evaluated. See also 19.5.2.5(17) for
pointer association. A missing function summary leaves a gap here.

**11: control and lifetime.** Attach guards to actions, including
single-line IF, and retain construct ancestry. Model entry, iteration
and exit events separately. DO CONCURRENT locality (11.1.7.5) includes
LOCAL, LOCAL_INIT, SHARED and REDUCE; distinguish the reduction's
iteration entity from its outside variable. Preserve CRITICAL, image
control, NOTIFY WAIT, termination and failure as observable events even
when no ordinary variable is mentioned. A future control-flow analysis
must account for branches, EXIT, CYCLE and early returns.

**12–13: I/O.** A transfer can update an external connection, position
and records, or touch internal character storage (12.4–9). Defined I/O
(12.6.4.8) adds calls. A successful asynchronous transfer defines ID=;
an error undefines it (12.6.2.9). WAIT and INQUIRE consume ID=. Pending
input can undefine variables before completion. On input error or EOF
apply 19.6.6(4); do not generalize that rule to EOR. IOSTAT= and IOMSG=
have different conditions. INQUIRE results can be undefined (12.10–11).
Formats govern item consumption, record positioning and DT dispatch
(13.4–8). List-directed and namelist null values preserve the item's
status (13.10.3, 13.11.3); some namelist members may never be supplied.
Treat unknown formats and group membership as explicit gaps.

**15: calls.** Use characteristics and interfaces (15.3–4), correspondence
and presence (15.5.2), then the selected specific (15.5.5–6).
``dummy_slots`` answers correspondence only. Forwarded optional dummies,
conditional arguments, disassociated pointers and unallocated allocatables
can make presence depend on execution. Handle passed objects, callbacks,
sequence association, elemental expansion and alternate returns explicitly
or report a gap. Never apply one generic candidate's intent to all
candidates. PURE, SIMPLE and ELEMENTAL (15.7–9) constrain behavior; none
alone proves that evaluating a reference has no observable effects.

For a present argument of a conforming invocation, apply 8.5.10,
8.5.19, 9.7.3.2 and 15.5.2.4–8:

* Ordinary IN prohibits definition and undefinition of the dummy. The
  body might never read it. Evaluating an actual expression has its own
  effects. INOUT requires definability and permits reads and changes.
* Ordinary OUT loses incoming definition on entry except for applicable
  default initialization. Account for prior finalization and deallocation
  of allocated subobjects. An allocated allocatable OUT actual is
  deallocated on invocation. No guarantee of a value on return follows.
* Pointer intent concerns association. OUT makes association undefined;
  IN can still permit modification through the pointer. A pointer actual
  passed to an ordinary nonpointer dummy can denote its target.
* VALUE associates a separate anonymous object. Do not transfer changes
  to that copy back to the caller. Copied pointer components may still
  reach shared targets. Unspecified intent leaves more possibilities open.
* Missing interfaces and unknown bodies need separate answers. An
  interface stub can establish entry effects and constraints while
  effects on global state remain unknown. Retain unavailable import
  provenance without inventing a signature or reading compiler modules.

**16–17: intrinsic and environmental state.** Attach effect rules to
the existing intrinsic identities and argument forms. Apply 16.2.1's
default intent only where specified. Distinguish presence, allocation,
association and shape inquiries from value use. Model MOVE_ALLOC
(16.9.147), MVBITS (16.9.148, including 16.2.1 paragraph 6), random
state, clocks and command execution individually. Atomic and collective
operations (16.5–6) require image and outcome information. IEEE modes,
flags, halting and status are observable per image (17.3–7, 17.9–11);
distinguish mode reads, flag changes, explicit setters and procedure
boundary restoration. Do not assume that ordinary arithmetic is
independent of the floating-point environment. Use
`the intrinsic inventory <intrinsics.csv>`_ for a later per-entry audit.

Proposed native inquiries
-------------------------

Keep the public surface in ``flint_semantics``. Proposed Fortran usage::

    type(effect_workspace) :: work
    type(statement_effects) :: result
    integer :: i

    call idx%statement_effects(s, result, work)
    do i = 1, result%count
        ! Inspect result%events(i), then its subject and evidence.
    end do
    ! Check coverage for each state domain before relying on an absence.

Use the primary statement number as today. Results own reusable,
contiguous buffers. The workspace owns scratch trees and maps and is
private to one worker. A query must work in isolation and out of order,
without a writer cursor. For a single reference, expose a companion
inquiry accepting its binding, selected interface and actual position
or node. Share its rules with the statement inquiry. Proposed contract:

* **Subject:** root identity plus a path of selectors, or a named state
  domain such as an I/O unit, random state, IEEE flags or synchronization.
  Keep value, allocation, association, presence and shape distinct.
* **Operation:** read, define, undefine, allocate, deallocate, associate,
  disassociate, invalidate association, invoke or synchronize. A statement
  can emit several events on different subjects. Preserve implicit calls.
* **Conditions:** distinguish evaluation, invocation, normal completion,
  failure and later completion. Reference an enclosing guard or mask.
  A required event under a guard is not an unconditional event.
* **Evidence:** distinguish language rule, selected interface, intrinsic
  specification and later body summary. Record required versus possible
  under the stated conditions. Keep interface permissions separate from
  observed body behavior. Report missing evidence as a coverage gap
  with a reason and affected domain. An unknown call may affect state
  outside its actuals. No events plus incomplete coverage proves nothing.
* **Provenance:** retain the primary statement and view-local token spans,
  including the triggering source of implicit effects. Preserve aliases,
  macro and include provenance through existing view mappings. A token
  span is not an edit authorization. Never return temporary tree indices.

Use integer classifications and indices, with strings at presentation
boundaries. A linked object uses owner and slot; a standalone object
uses view identity and declaration token. Keep procedure activations and
construct instances distinct. Resolve aliases to the extent justified,
preserving the original designator. A component declaration shared by
``left%x`` and ``right%x`` cannot identify either instance on its own.

Store paths in a statement-local pool. Represent ``a(i)%v(l:u:s)``
by the root, element, component and triplet selections. Include image
and team information, dereference steps, substring bounds, complex
parts and vector subscripts as applicable. Represent unknown bounds
symbolically. Track whole, selected and unknown extent separately from
certainty. Answer overlap with proven disjoint, proven overlap or unknown;
retain exact identity when established. Empty sections touch no elements.
Never infer disjointness just from unequal names, dummy positions, symbolic
subscripts or missing attributes. Respect the exceptions in 15.5.2.14
and the storage rules of 19.5.3.

MOM6 baseline and allocation budget
-----------------------------------

Measured on Linux with GNU Fortran 16.2.1, six OpenMP threads, MOM6
``a90e165cf`` and FMS ``370bbf66``. Use the default CLI processor model.
The linked selection matches ``tools/corpus.py --semantic --linked
--corpus mom6``. Reproduce the populations from the repository root::

    export OMP_NUM_THREADS=6
    set -- -Isamples/mom6/src/framework -Isamples/mom6/config_src/memory/dynamic_symmetric \
        --exclude samples/mom6/src/parameterizations/CVmix samples/mom6/src
    build/flint index "$@" > /dev/null
    set -- "$@" -Isamples/fms/include -Isamples/fms/mpp/include \
        --dependency samples/mom6/config_src/external \
        --dependency samples/mom6/config_src/infra/FMS2 \
        --dependency samples/fms/time_manager/time_manager.F90 \
        --dependency samples/fms/mpp/mpp.F90 \
        --dependency samples/fms/platform/platform.F90
    build/flint tag --unresolved --json "$@" > /dev/null
    build/flint tag --dependencies --json "$@" > /dev/null
    build/flint tag --access --json "$@" > /dev/null

Wall time includes process startup; median after one warm-up, five
measured index runs and three runs per other mode. Memory is the largest
measured child ``ru_maxrss`` from Linux ``wait4``. JSON still incurs
serialization cost. The native row used a temporary benchmark driver
in place of rendering, with the same CLI loading, linking and index build.
It called ``%regions(access=.true.)`` and ``%dependencies`` with a fresh
cursor per file, reporting only counts. These are baseline measurements,
not predictions of Effects performance.

.. list-table::
   :header-rows: 1

   * - Mode
     - Median
     - Peak KiB
   * - Structural index, primary sources
     - 33 ms
     - 24,668
   * - Linked native dependency loop
     - 931 ms
     - 76,368
   * - Linked unresolved JSON
     - 1,060 ms
     - 77,600
   * - Linked dependency JSON
     - 2,183 ms
     - 77,612
   * - Linked access tree JSON
     - 5,306 ms
     - 75,608

Both the native loop and dependency JSON counted 247 files, 168,482
statements and 530,551 named occurrences. The maximum was 366 occurrences
in one statement. All statement regions reported complete coverage and
none reported parse failure. Of 82,387 occurrences labeled ``argument``,
66,965 carried ``argument_effect``. These count names, not actual slots.

A second native probe counted ``role_callee`` and ``role_argument``
regions. For each callee it requested ``%call_binding(s,slots)`` and
looked up ``%signature`` for allocated maps. Of 16,349 callee regions,
15,001 returned maps covering 73,955 positions against 78,693 argument
regions. The mapped dummies had 59,277 IN, 2,960 OUT, 9,738 INOUT and
1,980 unspecified intents. In noncallee regions ``%expression`` returned
18,276 nonzero function dummy slots. These are opportunities for
interface-based reasoning, not counts of known reads or writes.

On this build ``storage_size`` gives 84 bytes per occurrence, 44 per
binding, 112 per type fact, 32 per tree node and 24 per expression
region. Retaining all occurrences alone would cost about 42.5 MiB.
At a design budget of 24 bytes per event, one event per occurrence
would add 12.1 MiB if retained, before paths or multiple events.
Keep events and paths local to the current statement. At this
population's maximum, 366 such events need about 8.6 KiB before spare
capacity. Grow geometrically; do not assume that maximum as a bound.
The largest noncallee tree had 8,654 nodes. Request slot buffers only
when needed. Preserve the structural index path and its 100 ms soft
target. Measure both native analysis and serialization again before
choosing a persistent procedure summary layout.

First implementation measurement
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Using the same linked configuration, a temporary driver replaced the
native dependency loop above with ``idx%statement_effects(s,result,work)``
for every primary statement. It reused the result and workspace per
file and summed event, subject and gap counts. The median was 837 ms
with a maximum of 74,676 KiB across three measured runs after warm-up.
This includes loading and linking. It excludes rendering, procedure
summaries and data flow. The inquiry skips unsupported statement kinds,
so its cost cannot predict the cost of full coverage.

The 168,482 statements produced 445,315 events and 413,456 subjects,
with at most 327 events in a statement. Only 10,897 statements had
no recorded gap. Of the overlapping gap counts, 91,526 involved
control context and 49,074 involved unsupported statement kinds,
including specifications. These counts distinguish the current
statement rules from the much broader expression parsing coverage.

Control context and argument propagation
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Repeating the statement measurement after adding nested control paths,
ordinary DO increments and simple associate identities yielded 472,132
events and 413,069 subjects. Of 168,482 statements, 66,764 had no
recorded gap, including 39,152 with at least one event. The other
27,612 include construct boundaries such as END IF. Control gaps fell
from 91,526 to 970. A known control path says which tests govern an
action; it does not establish that the action executes. The median
was 924 ms and peak memory 76,132 KiB. As above, this excludes
the optional summary and data-flow passes.

The native tests also exercise propagation through renamed imports,
recursive calls and reordered keywords. They distinguish changes to a
VALUE copy from changes to a caller's object, and an element definition
from a guaranteed definition of an entire array. Unresolved calls and
general storage overlap still preclude relying on absent effects.

Sections, locality and implicit calls
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The next linked MOM6 measurement produced 484,578 events and 413,069
subjects. Of 168,482 statements, 67,999 had no recorded gap, including
40,387 with events. The median was 923 ms for three measured runs;
peak memory was 75,356 KiB in those runs. The scan excludes summary
propagation and flow. The bounds-checked traversal exercises both.

The statement rules now distinguish type and length inquiries, ordinary
intrinsic value reads and external state. The intrinsic gap count fell
from 6,772 to zero on this input, while environmental gaps rose from
18,191 to 19,238. This measures recognized calls under this configuration.
Unresolved procedures can still have interface or body gaps, and many
intrinsics outside this corpus lack detailed rules. All 29 generic
subroutines in the native catalog have argument effect descriptions.
Argument association alone cannot establish validity or runtime outcomes.

Focused tests exercise disjoint strides, reversed and empty sections,
pointer writes, ASSOCIATE selectors, DO CONCURRENT locality, local FINAL
procedures and asynchronous input. General storage association, dynamic
finalization and matching a WAIT to pending transfers remain open.

Named storage and control-flow joins
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Subclause 19.6.6 paragraph 1(3) distinguishes unsaved local variables
from unsaved named common. At RETURN and procedure END, Flint records
undefinition of unsaved local EQUIVALENCE members. For named common
the event is possible: the variable must have been defined or redefined
and another active scope can keep it defined. Nonpointer blank common
survives return under 8.10.2.5 paragraph 1 even without SAVE. The
``common-return`` and ``equiv-exit`` probes check these distinctions.

RETURN and procedure END now use the same local lifetime checks as
END BLOCK. An early RETURN visits active BLOCK scopes from the inside
out. EXIT and CYCLE use the construct link to identify intervening
BLOCK scopes. Unsaved allocatable locals can be deallocated (9.7.3.2 paragraphs
2–3); the function result and its subobjects survive. Pointer
association can become undefined without deallocating the target
(19.5.2.5 items 9 and 11). Local component paths retain possible
deallocation and finalization events. One path can represent repeated
components of an array. Automatic deallocation of a local coarray can
imply synchronization. Dynamic dispatch, recursive structures,
escaping targets, team state and nonlocal transfers
still need additional evidence.

The same storage positions support the linked COMMON inquiry and
local overlap checks. The tests distinguish total association from
partial association of double precision and default complex entities
(19.6.5 items 12–13 and 19.6.6 item 1). A shared position is insufficient
to propagate every possible state change, so the alias gap remains.

Combining the 247 MOM6 file results under a single link yielded 2,625
procedure summaries. Before propagation, 257 summaries held 563 module
storage entries. After propagation, 1,398 summaries held 9,937 entries.
An entry counts a procedure and object pair, including objects passed
to dummies. It does not count writes or distinct global variables.
The bounds-checked probe also advanced both flow and transfer cursors.
The separate statement scan retained 67,999 statements without recorded
gaps and 484,578 events. Its median was 942 ms with a measured peak of
75,892 KiB. Storage propagation and both cursors are outside that timing.

The tests cover renamed module objects, forwarding a module array
element, block IF joins, relative offsets from a named constant, bare
EQUIVALENCE groups, local parent finalizers under TYPE IS and candidate
WAIT matches by literal unit and ID. Unknown offsets, general COMMON
layouts, unrestricted dynamic dispatch, arbitrary branches and pending
transfers across calls still require more evidence.

Clause 8 Effects handoff
------------------------

The statement inquiry now distinguishes three times at which a
declaration can matter:

* Initial state (19.5.2.2 and 19.6.3): explicit values, initial pointer
  status and simple DATA objects. Procedure summaries omit these events.
* Entry (19.6.5 items 21, 23, 24 and 28): known empty automatic objects
  and default component initialization for supported local types and
  OUT dummies. A saved local retains its state across invocations.
* Termination: procedure summaries include cleanup at END as well as
  explicit RETURN. Known zero-sized arrays and zero-length strings
  remain defined (19.6.2). A FINAL call can make I/O reachable even
  when the procedure contains no explicit calls.

Open cases include partial DATA initialization, saved component defaults,
implicit objects, unresolved types, and cleanup along arbitrary transfers.
Keep the gaps visible to consumers. The `structural control-flow graph
<cli.rst#control-flow-graphs>`_ uses parsed statements without requiring
Effects. It retains statement numbers so later data flow can attach events
to basic blocks. A single-line IF has separate test and action nodes;
the statement number alone does not distinguish them.

``effect_controls`` derives a statement's enclosing predicates from the
composed statement view. It records separate prefixes for evaluation and
action. In ``where (m) a = sum(b)``, the read of ``m`` precedes the mask,
the definition of ``a`` is masked, and the reduction reads ``b`` outside
the mask. All three retain any surrounding loop and selected arm.
``collect_effects`` identifies the events and applies these prefixes.
The prefixes describe lexical context; determining which statement can
execute next requires control-flow edges.

Implementation order and acceptance tests
-----------------------------------------

1. **Direct effects.** Add the statement inquiry, explicit coverage
   gaps and paths for ordinary assignments. Test selectors on both sides,
   overlapping sections, empty sections, complex parts, substrings,
   nested components, masked and guarded assignments. Exercise a long
   expression followed by a short one and query statements out of order.
2. **Interfaces and pointer state.** Consume the existing maps once.
   Test reordered keywords, optional forwarding, VALUE, pointer IN and
   OUT, allocatable OUT, generic selection, hidden globals, unknown
   interfaces and the pointer example above. A stub can refine an
   argument constraint without proving the absence of other effects.
3. **Implicit and nonlocal events.** Add allocation and finalization,
   procedure and block lifetimes, I/O outcomes and namelists, intrinsic
   and IEEE rules, images and synchronization. Until covered, emit
   specific gaps, including for statements with no expression regions.
4. **Summaries and flow.** Project effects onto dummy positions,
   persistent storage and external state. Then handle recursive call
   groups, control-flow joins and overlap. Only use absence of effects
   to justify a transformation when all relevant domains and paths are
   covered. Keep the existing CLI fields stable throughout.
5. **Loops and data flow.** Use dominance to identify natural loops and
   their exits. Track reaching definitions and liveness across joins and
   loop iterations. Test alternate entries, early returns and unknown
   targets before diagnosing possibly undefined reads.
6. **Task dependency graphs.** Explore which computations must run in
   order. Combine control dependencies with reads, writes, aliasing,
   calls, I/O and synchronization. Test independent computations feeding
   one consumer, then introduce shared storage or an unknown call and
   check that Flint withholds any claim of independence. Treat runtime
   costs and scheduling as separate questions.
