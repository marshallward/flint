Assignment semantics: Fortran 2023 clause 10.2
===============================================

Review of ``d92b76e`` against `J3/24-007
<https://j3-fortran.org/doc/year/24/24-007.pdf>`_. The 51 additional
`native probes <../tests/completeness.f90>`_ found 46 requested answers,
two missing answers and three contradictions. Run the current probes with
``make review-completeness``. See the `review table <completeness.csv>`_
for the exact question, stage, production and constraint for each case.

**Follow-up:** the three WHERE contradictions and the missing procedure
pointer attributes are corrected. The new `assignment inquiry
<frontend.rst#assignment-checks>`_ checks both operands and selects
ordinary defined assignment specifics, including under WHERE.

WHERE evaluation
----------------

Consider independent assignments with integer arrays ``a(2)``, ``b(2)``
and logical mask ``m(2)``. In every row the destination is masked.
The table concerns evaluation of the right side.

.. list-table::
   :header-rows: 1

   * - Statement
     - Required by 10.2.3.2 paragraphs 9–12
     - Original observation
   * - ``where(m) a=b``
     - Select elements of ``b`` under the mask.
     - Masked read.
   * - ``where(m) a=abs(b)``
     - Invoke elemental ABS under the mask.
     - Masked call and read.
   * - ``where(m) a=sum(b)``
     - Evaluate the reduction and its argument without the mask.
     - Masked call and read.
   * - ``where(m) a=sum(abs(b))``
     - The enclosing SUM requires unmasked evaluation of ABS and ``b``.
     - Masked inner call and read.
   * - ``where(m) a=[b(2),b(1)]``
     - Evaluate the constructor without the mask.
     - Masked element reads.

For example, with ``m=[.true.,.false.]`` and ``b=[2,7]``, the first
element of ``a`` in the SUM example receives 9. Dropping the read of
``b(2)`` because ``m(2)`` is false would change the answer.

``statement_effects.f90`` now walks masked expression trees using
reusable workspace. It uses the intrinsic catalog or the selected user
interface to distinguish elemental calls. Constructors and nonelemental
calls remove the WHERE masks throughout their subtrees. Sibling
expressions and use of the result retain their own conditions. Unresolved
references can leave ``gap_control``.

The probes check both ``masked`` and ``depth``: clearing the flag alone
would still leave the mask on the event's path. Additional tests exercise
nested WHERE masks, ELSEWHERE, IF and DO, including the remaining
``guard`` after removing masks.

Intrinsic and defined assignment
--------------------------------

The examples below separate evidence available to a client from the
decision the client still needs.

* **C1015**. ``integer a(*)`` supplies the assumed-size attribute.
  ``a(1)=0`` gives a scalar selection; ``a=0`` violates the whole-array
  restriction. The statement inquiry combines a declaration and selection
  that a generic expression requirement cannot inspect together.
* **10.2.1.2 paragraph 1 and table 10.8**. An integer array can receive
  a real scalar. The inquiry retains both original categories and ranks.
  The same evidence exposes a scalar integer receiving an array or a
  logical value. In the fixtures there is no defined assignment to make
  either combination valid. All three have zero Effects gaps. No
  conversion or rewrite is necessary to check these cases. The inquiry
  accepts the first and rejects the other two.
* **Conformability**. For ``x=y`` with ``integer x(:),y(:)``, both ranks
  and declaration spans are available. Equality of extents can depend
  on the caller. A positive verdict based on rank alone would be unsafe.
* **10.2.1.3**. The whole allocatable array case reports possible
  allocation. The section ``a(:)`` and substring ``s(:)`` cases do
  not report reallocation of the base. For ``a(2:4)=a(1:3)``, the flow
  cursor finds the preceding whole-array assignment for the read.
  This tests a specific overlap; event order alone cannot establish
  evaluation order.
* **10.2.1.4–5 and C1035**. The ordinary and masked generic assignment
  examples now expose an implicit call to ``put``. The masked example
  declares an elemental specific with a scalar derived-type OUT dummy.
  A second example selects a nonelemental specific with an array first
  dummy and reports an elementality violation. A linked two-file test
  checks that different RHS types select different procedures.

Assignment survey
-----------------

``python tools/corpus.py --assignments --review --details sites.jsonl`` runs
the statement inquiry on each recognized assignment candidate. The
following comparison uses the same report driver on ``192ff73`` and
after consolidation, with the corpus inputs in `completeness.rst
<completeness.rst>`_. The default run links each project internally.
The stdlib row combines three separate runs; LFortran includes the
fixed-form groups.

=================  ==========  ==============  =============  =========
Input              Candidates  Unknown before  Unknown after  Invalid
=================  ==========  ==============  =============  =========
MOM6                   46,275           9,464          2,802          0
LAPACK                100,240          10,701          2,999          0
LFortran               53,453          16,320         12,082          5
Generated stdlib      129,257          17,827         17,628          0
=================  ==========  ==============  =============  =========

The four fixed inputs contain 329,225 candidates. Of 3,769 unchecked
sites, 3,736 are recognized pointer assignments and 33 are LFortran
sites without a usable operand pair. Flint itself changed during the
comparison; the final self-survey found 1,382 unknown out of 7,469
candidates and no invalid assignments.

All six initial invalid results were inspected. ``interface_01.f90``
exposed a false positive: ``INTENT(IN OUT)`` was treated as input only.
The five remaining sites in ``logical4.f90`` and
``logical_to_integer_cast.f90`` use integer/logical conversions outside
Fortran 2023 intrinsic assignment. No new invalid results appeared.

Shared destination checks resolve many component writes. Conversely,
97 previously accepted sites now lack evidence of definability, including
vector subscripts where repeated values matter. Explicit EXTERNAL and a
declared result type supply scalar rank for implicit-interface functions
such as LAPACK's ``LSAME``. Linked type-bound assignment increases
LFortran's selected specifics from 91 to 170.

The first reported uncertainty is dispatch at 10,872 sites, shape at
9,666, operand information at 9,336, rank at 2,954, destination at
2,644 and type compatibility at 39. Adding source providers with
``--linked`` reduces MOM6 unknowns to 2,229 and stdlib test and example
unknowns to 3,969 and 332 respectively. These counts measure available
evidence. They cannot establish the correctness of each accepted site.

Pointer assignment
------------------

``action_syntax`` separates the sides and locates a bounds suffix.
``execution_forms`` distinguishes bounds specifications from remapping.
The operands and their declarations supply additional evidence:

.. list-table::
   :header-rows: 1

   * - Constraints
     - Evidence exercised
     - Remaining question
   * - C1016–C1017
     - Integer versus real and two unlimited polymorphic operands.
     - Type compatibility, kind equality and permitted exceptions.
   * - C1018–C1022
     - Lower-only bounds, two remapped dimensions, vector bounds and
       unequal ranks without remapping.
     - Compare counts and constant vector sizes with pointer rank;
       apply rank equality only when required.
   * - C1023–C1027
     - VOLATILE mismatch on a coarray target, POINTER declarations,
       scalar component base, pointer component and image selection.
     - Combine declaration evidence with the actual designator path,
       including attributes declared separately.
   * - C1028–C1029
     - An array with a vector subscript binds as data. The selection
       and coindexed target examples retain evidence of prohibited forms.
     - Check target eligibility, including functions returning pointers.
   * - C1030–C1031
     - Scalar base and procedure pointer component attributes.
     - Verify the complete base and declared component restrictions.
   * - C1032–C1034
     - An internal procedure can be a target without being called.
       A header exposes ELEMENTAL. The factory case below now retains
       result attributes.
     - Check the permitted procedure class and interface characteristics
       of the actual target.

In ``q=>get()`` the preliminary binding identifies a procedure and
inference selects the local function ``get``. The function declares
``procedure(f),pointer::ptr`` as its result. The original inquiry lost
both attributes. ``function_call`` now preserves both on the reference
while retaining the identity of ``get``. The tests cover a local function
and a renamed import from a second source file. An unknown result must
not be interpreted as proof of an ineligible target.

The flow probe for ``q(1:2)=>a`` verifies only that a subsequent
``q=2`` does not become the writer of ``a(4)``. An unknown writer
satisfies that conservative check. Target size, contiguity and allocation
state still matter under 10.2.2.3 even if every syntax check succeeds.

Constructs and remaining limits
--------------------------------

* **C1036 and C1038**: links accept case differences and flag mismatched
  END WHERE and END FORALL names. This does not exhaust ELSEWHERE names
  or missing names.
* **C1037 and C1041**: the deliberately invalid branch examples retain
  a label position and construct parent. A branch check must resolve
  the incoming transfer. A label alone cannot establish a violation.
* **C1039 and C1040**: the forbidden index assignment retains the
  index identity; an explicit function reference resolves to its local
  definition. Checking purity also needs implicit calls, including
  defined operations, assignment and finalization.
* **10.2.4**: the single-line FORALL case exposes the assignment
  and a scoped index. Multiple iterations targeting one object,
  staging of evaluation and updates, and the lifetime of the mask
  require further review.

All 27 numbered constraints from C1015 through C1041 now have at least
one related probe. Several probes deliberately test only a prerequisite.
The `full review <completeness.rst>`_ describes how to regenerate the
constraint worksheet. Unreviewed prose includes derived and enumeration
type conformance, deferred type parameters, coarray restrictions and
procedure pointer host lifetime.
