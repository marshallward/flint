Assignment semantics: Fortran 2023 clause 10.2
===============================================

Review of ``d92b76e`` against `J3/24-007
<https://j3-fortran.org/doc/year/24/24-007.pdf>`_. The 51 additional
`native probes <../tests/completeness.f90>`_ found 46 requested answers,
two missing answers and three contradictions. Reproduce them with
``make review-completeness``. See the `review table <completeness.csv>`_
for the exact question, stage, production and constraint for each case.

**The highest priority is WHERE evaluation.** Three valid examples
produce incorrect masking evidence with zero recorded gaps. Separately,
Flint retains useful evidence for several invalid assignments without
issuing a legality verdict. Those cases have different implications
for clients.

WHERE evaluation
----------------

Consider independent assignments with integer arrays ``a(2)``, ``b(2)``
and logical mask ``m(2)``. In every row the destination is masked.
The table concerns evaluation of the right side.

.. list-table::
   :header-rows: 1

   * - Statement
     - Required by 10.2.3.2 paragraphs 9–12
     - Observed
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

``statement_effects.f90`` establishes the mask for the action. Its
event emitter treats the condition and mask regions specially, but
ordinary occurrences within a right-hand expression inherit the same
control path. The distinction must be made within the expression tree.
The probes check both ``masked`` and ``depth``: clearing the flag alone
would still leave the mask on the event's path.

A correction needs to preserve surrounding IF and loop conditions,
remove WHERE masks for evaluation of the appropriate subtrees and
restore the mask for use of the result. It should use the resolved
procedure's elemental characteristic, including for user procedures
and intrinsic renames. If this characteristic is unknown, retain
uncertainty. Add nested constructs and mask expressions to the tests
before treating the rule as covered.

Intrinsic and defined assignment
--------------------------------

The examples below separate evidence available to a client from the
decision the client still needs.

* **C1015**. ``integer a(*)`` supplies the assumed-size attribute.
  ``a(1)=0`` gives a scalar selection; ``a=0`` violates the whole-array
  restriction. A generic expression requirement compares a type fact
  and cannot inspect the declaration and selection together.
* **10.2.1.2 paragraph 1 and table 10.8**. An integer array can receive
  a real scalar. The inquiry retains both original categories and ranks.
  The same evidence exposes a scalar integer receiving an array or a
  logical value. In the fixtures there is no defined assignment to make
  either combination valid. All three have zero Effects gaps. No
  conversion or rewrite is necessary to check these cases.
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
  examples both lack an implicit call to ``put``. The masked example
  declares an elemental specific with a scalar derived-type OUT dummy.
  The generic must be resolved before checking elementality or propagating
  the specific's effects. Both cases retain ``gap_implicit``.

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
       A header exposes ELEMENTAL. The factory case below loses
       result attributes.
     - Check the permitted procedure class and interface characteristics
       of the actual target.

In ``q=>get()`` the preliminary binding identifies a procedure and
inference selects the local function ``get``. The function declares
``procedure(f),pointer::ptr`` as its result. The reference returns
neither POINTER nor procedure attributes. In ``expression_types.f90``,
``function_call`` computes a result type and stores a call binding.
The direct procedure pointer declaration and component cases both
retain the attributes. A client needs **result characteristics separate
from the identity of the invoked procedure**. An unknown result must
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
