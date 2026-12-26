Semantic completeness review
============================

Baseline: ``6ad24ff``, reviewed against the `Fortran 2023 working draft
J3/24-007 <https://j3-fortran.org/doc/year/24/24-007.pdf>`_. Start with
`the entity inventory <intrinsics.csv>`_ for clauses 16–18. It covers
217 standard generic procedures, 79 specific-function entries and 202
entities defined in the five intrinsic modules. The 498 rows count
language requirements; several rows share a spelling.

The biggest gap is between identifying a possible intrinsic and knowing
which procedure a reference denotes. Of 186 standard generic functions,
176 appear in Flint's callable list. Of these, 113 received an intrinsic
binding in the expression probes, and 112 supplied a result category.
Two additional functions from IEEE_ARITHMETIC bind and supply a category.
For example, ``merge(1,2,.true.)`` parses and ``merge`` is listed, yet the
reference remains unresolved. ``null(mold=p)`` binds but its result
stays unknown even with ``integer, pointer :: p``.

The `corpus review <semantic-review.rst>`_ measures how frequently
Flint supplies an answer on particular sources. A common scalar name
can contribute thousands of known roots there and just one entry here.
Neither measure establishes the correctness of an answer.

Reproducing the review
----------------------

From the repository root::

    make -j8 cli
    python tools/semantic_review.py
    python tools/semantic_review.py --details > review.txt

The default check also runs under ``make check-integration``. It uses
the checked-in CSV, ``src/intrinsics/intrinsics.inc``, the native executable and
the integration test names. It requires no compiler for the fixtures,
sample checkouts, PDF or network access.

Each run passes 540 sites through ``tag --access --json`` four ways:
a single file and a linked directory, each with unrestricted intrinsic
USE and with explicit ONLY renames. Operators use explicit generic
designators in the ONLY pass. Each input includes:

* 286 function references and 48 CALL sites, covering the alternatives
  in the procedure headings. The counts include module procedures.
* 79 calls with the argument kinds from tables 16.2 and 16.3.
* 113 constant references, 12 uses of objects declared with module
  types, and two comparisons of IEEE rounding modes.

The sweep checks extraction and parsing. Most unimplemented signatures
use placeholder names for required arguments. The probes do not enumerate
all optional combinations, validate a whole program or prove that a
processor supplies an optional facility. The tool also checks specific
positive results: category, kind and rank for 114 function controls, and
identity and available type facts for 73 constants. It checks the sets
of bound and typed functions against the inventory, so new answers prompt
review. ``--details`` adds each source site and the argument controls.

Reading the inventory
---------------------

* ``reference`` identifies a specification or table in J3/24-007.
  ``provider`` is the defining module or ``intrinsic`` for clause 16
  generics and specifics. A module procedure requires association with
  its module. A bare spelling cannot supply that association.
* ``entity`` gives the class. ``arguments`` records dummy names in
  order, brackets for optional arguments and ``|`` for alternate forms.
  For specific names it gives the argument type and kind, with the
  corresponding generic or conversion in ``result``.
* ``result`` summarizes the main dependency. ``kind?`` denotes an
  optional KIND selector. For elemental procedures, "same as first"
  refers to the element characteristics; conformable nonscalar actuals
  determine rank. A reduction without DIM is scalar; with DIM it removes
  one dimension. A location inquiry such as MAXLOC has its own rule.
  The sketches omit detailed dummy constraints and value semantics.
* ``callable_list`` checks exact spelling against ``src/intrinsics/intrinsics.inc``.
  ``listed`` also occurs for some module names and extensions. The
  parser recognizes ordinary reference syntax independently of this list.
* ``binding`` records dedicated entity recognition observable after
  inference. ``partial`` means that the generic can receive an intrinsic
  binding. ``parameter`` means the qualified module identity was recovered.
  These observations do not measure standalone ``%bind``.
* ``inference`` distinguishes partial result rules from verified
  ``category-kind-rank`` for default integer parameters. Character
  constants have category and rank; their numeric kind depends on the
  target's ``c_char``. ``n/a`` applies
  to entities without a function or value result.
* ``validation`` credits argument checks that gate inference. ``partial``
  can mean only arity and keyword checks. No row claims full constraint
  checking. ``open`` in any column means that the review found no
  dedicated implementation for that responsibility. For example, a
  syntactically derived object can have a type spelling even when the
  module type's identity is open.
* ``evidence`` points to a focused test in ``tests/integration/test_fast.py``
  or the parameter probe. Empty cells have no positive regression evidence
  assigned here. A successful syntax probe alone does not fill this column.

Clause 16: procedures and intrinsic modules
-------------------------------------------

**16.1–16.2, classification and argument association.** There are three
separate decisions in today's code:

1. The formatter and project linker consult ``intrinsic_catalog``.
   Of 217 generics, 205 are listed: 176 functions and 29 subroutines.
   The omissions include ``reduce``, ``get_team``, ``split`` and
   ``tokenize``. The original audit missed ``rank`` because of a
   trailing blank that Fortran already ignored in comparisons.
2. ``expression_bindings.f90`` considers local declarations, array
   shapes and linked bindings. The typed expression pass separately
   looks up the full identifier in the 115 modeled entries of the same
   catalog, then checks visibility. A catalog match alone cannot rule
   out a local declaration hiding an intrinsic.
3. ``argument_association`` maps actuals to dummy slots for both
   declared procedures and intrinsics. ``intrinsic_arguments`` uses up
   to eight fixed slots or numbered arguments for MAX and MIN. ``intrinsic_types``
   uses the resulting map to infer characteristics. For ``sum(a,x)``,
   a logical second actual selects MASK. An integer selects DIM. If
   either interpretation remains possible, association retains the
   unresolved node and result inference uses only common characteristics.

**16.3–16.6, models and subroutines.** Numeric and bit models impose
constraints on types and kinds; target values such as precision and bit
width may remain symbolic. The inventory includes 11 atomic and five
collective subroutines. CALL syntax exposes arguments, but the access
pass does not implement their individual effects. For example,
``atomic_ref(value,atom)`` reads ATOM and defines VALUE, whereas
``atomic_define(atom,value)`` defines ATOM. ``co_sum`` also depends on
RESULT_IMAGE. Runtime synchronization and the actual image set are
outside a static source descriptor.

**16.7–16.9, generics and specifics.** The specific tables have 57
unrestricted and 22 restricted entries. Of 34 listed spellings, 32
also name generics. Only ``alog`` and ``float`` add distinct spellings
to that list. A successful ``abs(0.5)`` probe cannot establish that
ABS can be passed as a specific procedure. Check actual procedures,
procedure pointer targets, initial targets and explicit interfaces
against the restrictions in 16.8. Preserve the conversions for AMAX0,
AMIN0, MAX1 and MIN1.

The current generic rules have different limits:

.. csv-table::
   :header: Family, Evidence, Remaining checks

   "PRESENT, ALLOCATED", "Optional dummy names, allocatable attributes and ARRAY or SCALAR keyword rank", "Incomplete declaration and designator evidence"
   ASSOCIATED, "Pointer and target attributes, rank, intrinsic category and decimal kind conflicts", "Defined association status, procedure interfaces, polymorphism and vector subscripts"
   "KIND, RANK", "Default integer scalar, intrinsic type or data object evidence", "Unresolved types and expressions"
   "SELECTED_INT_KIND, SELECTED_REAL_KIND, SELECTED_LOGICAL_KIND, SELECTED_CHAR_KIND", "Scalar arguments and positive selections from literal requests", "General constant expressions, negative failure codes and nonbinary reals"
   SHAPE, "Integer vector, assumed-size exclusion and simple KIND checks", "Dynamic availability, general constant expressions"
   HUGE, "Integer or real argument, scalar result of the same kind", "Numeric value of the model limit"
   RESHAPE, "Source type and kind, rank from SHAPE length, selected constant vector extents, source capacity, PAD and ORDER checks", "Dynamic sizes, general constant expressions, derived and character parameters"
   "Unary mathematics, AIMAG, CONJG", "Element category, component kind, rank and simple literal domain checks", "General value ranges, complex zero and processor rounding"
   "Binary mathematics and angles", "Unary or binary ATAN forms, scalar expansion, category, kind and nonzero constraints", "Symbolic kind equality, array values and general conformance"
   "AINT, ANINT, FLOOR, CEILING, NINT, EXPONENT", "Real operand, elemental rank, default or selected kind", "Representability and general kind expressions"
   "INT, REAL, DBLE, CMPLX, LOGICAL", "Numeric and logical operands, BOZ eligibility, symbolic KIND and positional CMPLX alternatives", "Enumeration forms, target bit patterns and general kind expressions"
   "ALL, ANY, COUNT", "Logical mask, literal DIM bounds, result kind and rank reduction", "Symbolic DIM and general KIND expressions"
   "SUM, PRODUCT, MAXVAL, MINVAL", "Element characteristics, DIM or MASK association, rank and simple extent checks", "General mask conformance and symbolic DIM"
   "MIN, MAX", "Variadic keywords, scalar expansion, longest character length, category, kind and simple extent checks", "General conformance and symbolic kinds"
   "ADJUSTL, ADJUSTR, TRIM, REPEAT", "Kind, rank, literal lengths and copy counts", "Runtime values and general length expressions"
   "LEN, LEN_TRIM, INDEX, SCAN, VERIFY", "Scalar inquiry or elemental rank, KIND, BACK and argument conformance", "Deferred lengths and symbolic extents"
   "CHAR, ACHAR, ICHAR, IACHAR", "Elemental rank, KIND and single-character lengths", "Processor-dependent code ranges"
   "LGE, LGT, LLE, LLT", "Default logical result, character kind and conformance", "Unknown character sets and symbolic extents"
   "SIZE, LBOUND, UBOUND", "Array rank, scalar or vector result, literal DIM bounds and simple KIND checks", "Dynamic availability, symbolic DIM and general constant expressions"
   "LCOBOUND, UCOBOUND", "Vector or scalar with DIM", "Corank, DIM range and coarray eligibility"
   "THIS_IMAGE, NUM_IMAGES, IMAGE_INDEX", "Selected team and coarray forms", "Team identity, cosubscript shape and overload constraints"
   NULL, "Binding only", "MOLD characteristics, then permitted contextual sources in table 16.5"

**Inquiry checks.** ``size(1)`` has invalid arguments and an integer
result. Failed association such as ``size(kind=4)`` leaves the result
unknown. ``allocated(1)``, ``associated(1)`` and ``present(1)`` have
invalid arguments and logical results. ``any([.true.],dim=2)`` reports
``dim_range`` while retaining its logical result.

``present(x)`` requires an accessible optional dummy name; ``present((x))``
is invalid. ``allocated(a)`` requires an allocatable object regardless of
its current allocation. ``associated(p)`` requires a pointer whose
association status is defined, so a pointer declaration alone gives
unknown. A known incompatibility with TARGET still gives invalid.

An assumed-rank dummy permits ``size(a)``. For an assumed-size array,
SIZE and UBOUND require DIM strictly below its rank; LBOUND permits
the last dimension or no DIM. LBOUND, UBOUND and COUNT exclude an
optional dummy as DIM. The checker compares signed integer
literals to the rank without folding expressions. Unknown runtime bounds,
allocation, pointer association or optional presence can leave the
answer unknown. Project summaries retain explicit declaration attributes
through renaming. Separate attribute statements in imported scopes and
component references can still lack evidence even when their rank
is available. The shared KIND check accepts scalar integer
literals, known integer named constants, simple ``kind(x)`` inquiries
and literal calls to the four kind selection functions, rejects known local variables,
and leaves more complex expressions open. Processor support for the
requested kind is outside this check. ``tools/corpus.py --semantic``
counts checked references, including nested calls, separately from
root categories.

**Array reductions.** A scalar logical MASK is conformable with any
array. For array masks, Flint compares ranks and, on demand, extents
from simple signed literal bounds and constructors of scalar elements.
It recognizes a common source in expressions such as ``sum(a,a>0)``.
Equal rank alone leaves mask conformance unknown. The checker does not
evaluate symbolic bounds, section lengths or target-dependent kinds.
Literal SELECT RANK guards supply branch-local rank evidence.

**16.10, module inventory.** Counts use the defining provider. An entity
re-exported from another module retains its identity.

.. csv-table::
   :header: Module, Constants, Types, Functions, Subroutines, Operators, Verified constants

   ISO_FORTRAN_ENV, 36, 4, 2, 0, 0, 36
   ISO_C_BINDING, 39, 2, 5, 3, 0, 37
   IEEE_ARITHMETIC, 19, 2, 51, 4, 2, 0
   IEEE_EXCEPTIONS, 7, 3, 2, 8, 0, 0
   IEEE_FEATURES, 12, 1, 0, 0, 0, 0

``intrinsic_modules.f90`` identifies 65 integer parameters and eight
C characters. The four kind arrays have rank one. The probe checks
the qualified name after renaming; ``test_intrinsic_module_parameters``
also covers re-exports, conflicting imports and module nature.
``compiler_options()`` and ``compiler_version()`` have scalar default
character results, with lengths supplied by the processor. Neither
requires executing the compiler to describe those facts.

Clause 17: IEEE arithmetic
--------------------------

* **17.1–17.2:** IEEE_ARITHMETIC makes the public entities of
  IEEE_EXCEPTIONS accessible. Test the same flag imported through both
  paths, including renames and ONLY exclusions. The two comparison
  operators apply to pairs of class values or pairs of rounding modes.
  The availability of IEEE modules and feature constants is processor
  dependent. Do not infer availability from the host running Flint.
* **17.3–17.9:** Exceptions, modes, status, rounding, exceptional values
  and halting have observable effects. A descriptor can distinguish a
  query from a change to floating-point state without simulating either.
* **17.10–17.12:** All 65 procedure specifications have inventory rows.
  Use the individual headings for alternatives, such as the optional
  ROUND argument to IEEE_RINT. ``ieee_is_nan(x)`` and ``ieee_is_finite(x)``
  require an import from IEEE_ARITHMETIC. Flint checks for a real operand
  and returns default logical with the operand's rank. Processor support
  for the datatype and NaNs remains unchecked.

Clause 18: C interoperability
-----------------------------

* **18.1–18.3:** ``type(c_ptr)`` can be recorded as a derived type
  spelling. C_PTR and C_FUNPTR still need distinct provider identities,
  including through aliases. C_NULL_PTR and C_NULL_FUNPTR depend on
  those identities. C_SIZEOF gives a scalar ``integer(c_size_t)``;
  C_ASSOCIATED accepts matching pointer families. C_F_POINTER needs
  SHAPE and LOWER association and a definition effect on FPTR. The
  draft also specifies C_F_STRPOINTER and F_C_STRING. Neither appears
  in the callable list.
* **18.4–18.8:** C descriptors, the C header, CFI functions, formal
  parameter restrictions and lifetimes are outside the Fortran module
  count. Record Fortran-side rank, contiguity, allocation, pointer and
  lifetime requirements. C layout, host addresses and runtime descriptor
  contents require additional evidence.
* **18.9–18.10:** ``procedure_headers.f90`` reads language binding,
  ``regions.f90`` emits binding-name expressions and ``declarations.f90``
  recognizes the BIND attribute. This leaves interoperability of data
  and procedures, binding-label collisions, argument passing, exceptions
  and asynchronous lifetime restrictions to check separately.

Order of work
-------------

1. Extend the shared catalog to distinguish multiple identities under
   one spelling, including generic and specific procedures and entities
   supplied by modules. Check standalone binding, linked binding and inference
   on the same references, including missing providers and shadowing.
2. Extend type and attribute checks after argument association.
   Use the argument controls and NULL with and without
   MOLD as acceptance cases. Extend shape evidence to sections and
   imported bounds. Record effects for non-input arguments.
3. Add module type identities and re-export paths. Use C_PTR versus
   C_FUNPTR and IEEE flags shared between modules as counterexamples
   to spelling-only matching.
4. Extend the inventory beyond this pass. Start with scope and association
   (14, 19) and procedure characteristics (15), then types and attributes
   (7–8), designators and expressions (9–10), execution and I/O (11–13).
   Cross-reference concepts and source form (4–6) with the existing
   `grammar inventory <grammar.rst>`_. These areas have no comparable
   semantic row count yet.

When a row changes, add a focused positive test and a conflicting or
incomplete case, update the evidence and repeat the review. Run the
corpus survey separately to measure the practical impact.
