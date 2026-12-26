Native frontend review: where expression types come from
========================================================

Binding and inference before Effects
------------------------------------

This review starts from ``be1e1cf``. The earlier corpus investigations
below describe their respective revisions. For current API behavior see
`lexical name resolution <frontend.rst#lexical-name-resolution>`_.

What a missing module tells us
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Try the same client with and without a provider::

    build/flint tag --unresolved --json tests/imports/client.f90
    build/flint tag --dependencies --json --dependency tests/imports/fields.f90 tests/imports/client.f90

The client imports ``temp => temperature`` from ``fields``.
``project_summary`` already records both names. Previously the typed
resolver discarded that evidence when it could not find the module.
It also returned on the first missing explicit provider, so changing
the order of two USE statements could change the reported origin.
The resolver now carries the scope and named import slot through the
export cache. Distinct competing imports produce an ambiguous answer.
An unavailable wildcard import leaves lookup incomplete; it supplies
no evidence that the module exports a particular spelling.

This is useful even when no interface is available. For example::

    build/flint tag --unresolved --json -L 805 -Isamples/mom6/src/framework \
        -Isamples/mom6/config_src/memory/dynamic_symmetric \
        samples/mom6/src/framework/MOM_netcdf.F90

Flint can identify the requested ``netcdf`` export ``nf90_strerror``
without inferring a character result from its use inside ``trim``.
An interface supplied as Fortran source can answer the remaining
questions. Compiler module files are outside the dependency model.

Ownership and identity
~~~~~~~~~~~~~~~~~~~~~~

* A token number identifies an occurrence within a particular view.
  The linked resolver uses scope and slot numbers. For an opaque import
  the slot denotes a USE item. Never pass that pair to an object inquiry.
  ``idx%resolve_name`` returns copied provenance and a status; clients
  need no access to internal slot tables.
* A lexical answer describes what a scope makes visible. For a generic,
  ``idx%provider`` on the inferred binding identifies the selected
  specific, which can come from a different file. Preserve this
  distinction when attaching effects to a procedure.
* ``tree%binding_part`` locates the binding of a reference such as
  ``a(i)``. ``tree%component_parent`` distinguishes a component from the
  initial part and from names inside selectors. Bind, Infer and access
  reporting share this structure. A lookup of ``x`` in the surrounding
  scope cannot identify the component in ``obj%x``.
* The linked name cache holds identities and incomplete lookup flags.
  Storing provider strings on every expression node would add allocation
  costs to ordinary inference. Instead the reader copies names on demand.
  Standalone inquiries pay for a single extra summary and link when first
  requested. Indexing and ordinary standalone inference skip this work.

Where Effects still needs evidence
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The `Effects review <effects-review.rst>`_ maps the Fortran 2023 rules
to these inquiries and measures the current cost on MOM6.

``access.f90`` records syntactic reads, writes and actual arguments.
``previous_write`` only connects local scalar assignments in a straight
line. A successful argument check does not establish whether a procedure
reads an actual, defines it, or changes other state.

``procedure_checks`` uses ``associate_actuals`` for generic applicability
and validation. The `optional dummy mapping <frontend.rst#mapping-actual-arguments-to-dummies>`_
exposes the selected specific's association for later effects inquiries.
For CALL, the temporary argument tree in ``idx%call_binding`` expires on
return, so the mapping uses source argument positions. For functions the
mapping uses direct argument nodes in the caller's tree. Keep dummy intent,
possible modification through aliases and observed body effects distinct.
An unavailable procedure must remain a possible source of side effects.

Earlier corpus investigations
------------------------------

For the clause-by-clause inventory see the
`semantic completeness review <semantic-completeness.rst>`_.
For corpus counts see `Intrinsic module parameters`_ and the
`coverage after the frontend refactor`_ baseline. The original review
starts at ``fdf6947``. The experimental
type pass now handles ASSOCIATE shadowing
as described in `Expression trees <cli.rst#expression-trees>`_.

Two problems need different remedies. Flint can miss a component type
that the project linker already has enough information to identify.
It can also give a confident but wrong answer when a new name hides a
host variable. Address the latter before using inferred types to justify
edits. For coverage, start with imported derived types.

One declaration, two answers
----------------------------

In the configured MOM6 sample, ``MOM_ALE.F90:50`` imports
``verticalGrid_type`` from ``MOM_verticalGrid``. Line 175 declares
``GV`` with that type. Line 264 uses ``GV%H_subroundoff`` twice.
``MOM_verticalGrid.F90:57`` declares the component as default real.
Try these commands from the repository root::

    src=samples/mom6/src
    mem=samples/mom6/config_src/memory/dynamic_symmetric
    build/flint uses verticalGrid_type -I "$src/framework" -I "$mem" \
        --exclude "$src/parameterizations/CVmix" "$src"
    build/flint tag --types -L 264 -I "$src/framework" -I "$mem" \
        "$src/ALE/MOM_ALE.F90" "$src/core/MOM_verticalGrid.F90"

``uses`` identifies the declaration in ``MOM_ALE::ALE_init``. The tree
knows ``GV : type(verticalGrid_type)`` but reports ``H_subroundoff`` as
unknown. Supplying both files to ``tag`` still analyzes each separately.

The relevant decisions in the native frontend are:

* ``src/cli/cli.f90`` requests project summaries for selected formatting
  rules. ``tag_source`` in ``src/cli/tag.f90`` builds a file-local name table.
  The ``-L`` filter selects output after classification.
* ``bind_references`` in ``src/semantics/expression_bindings.f90`` can accept a checked
  binding map. It annotates bare names with lists. The independent
  ``infer_types`` pass in ``src/semantics/expression_types.f90`` follows local and
  host declarations. Its ``declared`` routine correctly starts type
  lookup in the declaring scope, but ``definition`` is a local statement
  number. There is no way to follow it into another file.
* ``summarize_source`` in ``src/project/project_summary.f90`` records a site of form
  ``site_type`` for a declared type name when navigation is requested. The
  linker can follow a USE rename at that site. The ordinary formatter
  summary omits those sites. Its operand selection is tailored to sums
  containing at least two plus signs. Passing that map to the tree
  reader alone would miss the example above.
* ``object_info`` retains an integer or real category for some members.
  It lacks the full declaration's kind, rank and derived type identity.
  ``file_bindings`` deliberately clears foreign statement numbers when
  projecting a result. Its owner and object slot still identify a project
  object. Keep this boundary: a foreign statement number could silently
  select an unrelated declaration in the caller.

What the project already knows
------------------------------

A read-only probe linked against ``libflint_frontend.a`` used the 245
files selected above. Of 222,811 parsed regions, 55,614 had an unknown
root category. The table partitions the 28,695 whose root was a
``component`` node. Each occurrence is counted once, at the first part
whose category was missing.

.. csv-table::
   :header: Evidence at the first missing part, Occurrences

   Imported type with a final integer member, 21575
   Imported type with a final real member, 3927
   Final member present without a numeric category, 2178
   Intermediate member requires another type lookup, 481
   Local type known but direct member missing, 390
   Opaque type import, 85
   Imported type found but no matching object slot, 59

The 25,502 numeric matches cover 563 distinct member slots in 30 linked
types. They are lookup candidates. The count does not prove that every
reference is valid or that its result kind and rank are known. In
particular, a procedure binding can also have a parenthesized list.

The distinction between uses and declarations affects the design:

* The matches refer back to just 2,053 distinct type-name tokens in
  declarations. Of the matches, 15,190 are array bounds. For example,
  ``MOM_ALE.F90:448`` expands three shape macros into five component
  expressions. The 25,502 semantic occurrences have only 19,451 distinct
  file and starting-byte pairs. Count by token occurrence, cache by
  declaration identity, and retain physical offsets for presentation.
* In a separate traversal, 5,281 of the 6,671 unknown roots labelled
  ``add``, ``sub``, ``mul`` or ``div`` contained at least one matching
  numeric component. Other operands can still prevent inference. These
  counts overlap by containment and must not be added to the table.
* Of 11,870 unknown ``reference`` roots, 7,253 had an intrinsic binding
  at the first token. Intrinsic identity alone does not give a result
  type. For example, ``size`` has a kind argument and ``sum`` can change
  rank. Handle intrinsic signatures separately from component lookup.

To repeat the comparison, summarize semantic views with captured include
history, a pinned header cache and ``operands=.true.``. Link with
``collect_project(..., bindings_only=.true.)``. Reconstruct each view and
require a successful ``file_bindings`` projection. Run the ordinary
region reader and type pass. For each missing component, take the
preceding part's ``type_name`` token and query ``map%at``. With navigation
disabled, 28,305 such tokens counted by use were uncovered. Repeat with
``navigation=.true.`` (7,165 declaration sites across the project).
For a ``type_binding``, look up the folded member in the provider unit's
``objects`` and inspect its ``facts`` slot. Check visibility and exclude
indirect procedures. No fallback search by global type spelling was used.

Where a plausible answer is wrong
---------------------------------

This valid example exposed a separate failure::

    integer :: x
    real :: a
    associate (x => a)
      print *, x + 1
    end associate
    print *, x + 1

The prototype reports integer for both sums. The first is real. A
``BLOCK`` with a local ``real :: x`` works because it has its own
declaration scope. ``ASSOCIATE`` has a construct boundary but no binding
for the alias. Looking through it silently finds the outer integer.

The same distinction matters in ``MOM_EOS.F90:1782–1787``. Both calls
through ``t`` have the same statement scope and enclosing SELECT. They
are under different ``TYPE IS`` guards. A cache keyed only by scope and
spelling cannot represent both answers. The array-constructor index in
``MOM_netcdf.F90:221`` has an even shorter lifetime, already represented
by its control token. See the `grammar survey
<expression-grammar.rst#grammar-survey>`_.

Recommended sequence
--------------------

1. **Make shadowing safe.** Track which names a construct introduces
   and where they apply. Resolve an ASSOCIATE selector in the enclosing
   environment. Inside the body, an unsupported selector should yield
   unknown for that alias and prevent host fallback. Restore the host on
   exit. Use statement parent and guard links for constructs and the
   existing expression traversal for implied DOs.
2. **Resolve declared types once.** Let a frontend consumer request
   declaration type sites independently of navigation. Reuse the existing
   import resolver, including renames and ambiguous or opaque providers.
   For an opt-in project analysis, attach the resolved type identity to
   each applicable declarator. Keep local statement IDs and project unit
   IDs distinct. Check the snapshot on entry and keep linked summaries
   alive while using them. Preserve the single-file path for inspection.
3. **Share declaration facts.** Extract category, kind selector and rank
   from the same declaration reader for both local and project analyses.
   Store shared type specifications once and per-entity shape separately:
   ``real(wp) :: a, b(3)`` has two ranks. Preserve the defining scope of
   ``wp``. Use a member's declared type to continue a chain. Treat
   inherited members and procedure dispatch as separate extensions.
   For example, ``this%n`` in ``Recon1d_EMPLM_CWK.F90:63`` needs the
   ancestor in ``Recon1d_type.F90:18``. ``flint extends Recon1d --depth 8``
   already exposes that path with the project inputs above.
4. **Compare consumers before migration.** A two-file test importing
   ``real :: scale`` gives a ``real-addition-parentheses`` finding for
   ``print *, scale + scale + scale`` while ``tag --types`` reports
   unknown. Keep the diagnostic's existing statement scan until a
   comparison accounts for missing regions, binding differences and
   changed arithmetic decisions separately.

Acceptance cases should include a renamed import, two modules exporting
the same type spelling, a private component, stale and empty projections,
a shadowed alias, sibling guards and a nested implied DO. Check both
unknowns and incorrect known answers. Compare configured MOM6 and the
LFortran samples for output changes, peak memory and elapsed time.
Keep structural indexing free of expression work and avoid retaining
project-wide expression trees.

Follow-up: declarations in included source
------------------------------------------

At ``fd74306``, project navigation follows included statements. This
exposes another shadowing case. Put the following in ``m.F90`` and
``real :: x`` in an adjacent ``local.inc``::

    module m
      integer :: x
    contains
      subroutine run
    #include "local.inc"
        print *, x+1
      end subroutine
    end module

GNU Fortran accepts the example. At the review baseline ``fd74306``,
``flint tag --types --cpp m.F90`` reported an integer sum. The local
real declaration hides the module integer.

Two boundaries matter for the next change:

* ``inclusion::compose_includes`` builds a temporary statement stream
  with its own snapshot. ``source_locations`` maps offsets to paths and
  lines. ``file_bindings`` correctly rejects projection across snapshots.
* ``local_names%lookup`` and the project resolver both return
  ``binding_result``. For local data the owner and entity are a scope
  statement and a name token. For linked data they are a project unit
  and an object slot. A consumer needs to know which table owns the pair
  before dereferencing it.

``tag --types`` now builds its local name table in the same statement
stream as navigation. Each contiguous run copied from the primary file
has a statement shift and a token shift. ``primary_map`` uses these to
locate the scope and expression, then translate links back to the original
file. Repeated inclusions have distinct occurrences even when their paths
and lines agree. The joined view and map live only for the current file.
This fixes the example without projecting a project binding map across
snapshots. Resolving imports across translation units remains separate.

Refreshed measurements
~~~~~~~~~~~~~~~~~~~~~~

Using the same MOM6 options as above, revision ``a90e165cf`` has 247
files and 225,572 expression regions. All parsed; 56,145 had unknown
root categories, including 29,180 components. The earlier numeric member
probe has not been repeated on this revision.

LFortran ``b97b238a63`` has 8,545 ``.f90`` files. With ``--no-standard``
and the two scanner failures ``lapack_02.f90`` and
``fixed_form_empty_01.f90`` excluded, 220,960 of 221,221 regions parsed.
Of these, 153,733 had a known root category. Both excluded files use
fixed form. These counts describe the reader's output; they do not
measure correctness of known answers.

Declaration and symbol review
-----------------------------

At ``f3430a9`` the frontend already has a suitable identity for an
explicit declarator in a live view, and another for a linked object.
The missing pieces are a way to read the same facts through either
identity and a way to request bindings for the names an expression uses.
These are independent: a correct binding can still lack rank, and a
complete type description can belong to the wrong object.

Tracing a declaration
~~~~~~~~~~~~~~~~~~~~~

Put these declarations inside a module named ``provider``::

    integer, parameter :: wp = kind(1.d0)
    real(wp), dimension(3) :: a, b(2,2)
    real(wp) :: c
    dimension :: c(4)

GNU Fortran accepts this with ``-std=f2018``. In a contained subroutine,
``tag --types --json`` on ``print *, a, b, c, c(1)`` reports ranks 1, 2,
0 and unknown. The last two should be 1 and 0. A native probe followed
these objects through ``summarize``, ``collect_project`` and
``file_bindings``:

* ``syntax::classify`` owns the parsed ``declaration`` on the statement.
  ``spec`` and ``attributes`` are shared token spans. Each ``entity``
  has its own tokens and initialization span. The shape of ``b``
  overrides the shared shape. The separate ``dimension`` is an X
  statement outside the declaration.
* ``symbols::declared_entity`` gives ``a`` and ``b`` the same scope and
  statement but distinct entity ordinals and name tokens. ``local_names``
  indexes these and type definitions (ordinal zero). ``entity_role``
  uses the owner and argument list to distinguish components and dummies;
  a procedure can be either. Documentation uses this distinction and
  separately reads ``intent``. Regions need the actual bounds and
  initializer spans even when their values are unknown.
* ``expression_types::declared`` reads the specification and counts
  dimensions at lookup. ``expression_bindings::bind_references`` independently
  checks for array syntax to distinguish data from a call. Neither
  consults the separate ``dimension``. The project does notice it, in
  either order, but only rules out a type-only external declaration.
  ``scalar_type_only`` is a call-resolution hint: even an unrelated
  attribute can clear it. It cannot encode rank.
* ``project_summary::summarize_source::declare`` gives ``a`` and ``b`` different object slots
  with identical ``object_info``: real, same declaration statement,
  neither indirect nor type-only. No kind, shape or declarator ordinal
  survives there. ``numeric_type`` only distinguishes integer and real;
  a logical component and an unknown type both give zero. The addition
  diagnostic can use this limited answer without a complete type.
* In the client, ``use provider, only: x => a, b, c`` resolved ``x(1)``
  to the provider's slot for ``a``. ``file_bindings`` correctly cleared
  the foreign statement number. A client parameter also named ``wp``
  must never supply the meaning of the provider's selector. Keep spelling
  for display and a defining environment for lookup.

One further split occurs at function results. In ``function make()
result(out)`` with ``real(wp) :: out(3)``, the probe found a real object
slot for ``out`` and a procedure binding for ``make()``. The function's
``result_numeric`` was zero: the prefix scan had no type to read. Link
the procedure to its result entity, accounting for both explicit and
implicit result names. Keep the procedure and result identities distinct.

When a known answer is wrong
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Supply the provider above and this second module to ``tag --types``::

    module host
      implicit none
      integer :: x
    contains
      subroutine run
        use provider, only: x => a
        print *, x, x(1), x+x+x
      end subroutine
      subroutine sibling
        print *, x, x+x+x
      end subroutine
    end module

Flint reports integer in both procedures. In ``run``, ``x`` and the sum
are rank-one real and ``x(1)`` is scalar real. The sibling correctly
sees the host integer. ``format --only real-addition-parentheses``
flags only the first sum. Local declaration lookup walks straight to
the host because it has no entry for the rename.

Even with both ``operands`` and ``navigation`` enabled, a probe of
``print *, x, b, c, g%weight, make()`` found a site for ``make()`` but
none for the bare objects or component. ``project_summary::summarize_source::candidates`` requests
ordinary operands only for potential addition chains. A separate
``type(grid) :: g`` did have a type site resolving ``grid => box``.
Use that definition to look up ``weight`` in ``box``. Looking up
``weight`` in the caller's lexical scope could select an unrelated name.

There are also two meanings of ``binding_result%owner`` and ``%entity``.
For local data, ``local_names%lookup`` can return a scope statement and
name token. For linked data the pair indexes a project unit and object
slot. Both can have ``data_binding``. A nonzero declaration need not
mean local lookup: a linked same-file object can retain it. Keep
``entity_ref`` and linked references separate at the lookup boundary.
Distinguish an unrequested site from a requested but unresolved import.
An explicit rename must block host fallback even without its provider.

How common are these cases?
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

A disposable native probe counted classified primary statements,
excluding statements brought in by include composition. ``Multi`` counts
declarations with several entities; ``Shared`` counts entities on those
lines. ``Mixed`` counts declarations with different syntactic ranks,
counting top-level dimensions after applying each entity override.
``DIM`` counts standalone DIMENSION statements. ``RESULT`` counts
function headers with an explicit result clause, including interfaces.
These are syntax counts, not counts of incorrect answers.

============= ======== ======== ====== ====== ===== ==== ===========
Corpus           Decls Entities  Multi Shared Mixed  DIM RESULT/func
============= ======== ======== ====== ====== ===== ==== ===========
MOM6            35,504   46,972  3,899 15,367    33    0     162/594
LFortran        58,200   73,964  9,404 25,168 2,045   73 3,368/6,395
FMS library      6,809    8,761    834  2,786    15    0     187/414
stdlib source    1,811    2,106    136    431     1    0     137/204
============= ======== ======== ====== ====== ===== ==== ===========

MOM6 and LFortran use the refreshed selections above. FMS excludes
``test_fms`` and uses its include directories, ``constants`` and
``constants4`` without MPI/YAML defines. stdlib covers only the 24
Fortran files under ``src`` available without Fypp generation.
See ``MOM_regridding.F90:254`` (``integer :: i, j, k, nzf(4)``) and
LFortran's ``attr_dim_09.f90`` (a DIMENSION preceding the declaration
must leave like-named components alone).

First implementation boundary
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

1. Add a frontend query taking a live view, classified statements and
   ``entity_ref``. Share specification and shape decoding between
   reference binding and typing. Preserve the selector and shape spans;
   distinguish scalar, known array rank and unknown rank. Collect
   separate DIMENSION contributions in the declaring scope before
   answering queries. Test both orders, entity overrides, nested bounds
   and unrelated components. Keep roles and callability independent.
2. Make explicit imports participate in shadowing. Request type sites
   and expression base names independently of formatter heuristics.
   Test the two modules above with and without the provider, reversed
   file order, ambiguous providers and a local construct alias. Resolve
   in the composed view when includes are present. Validate the snapshot
   before consulting any token-indexed map.
3. For linked consumers, retain compact facts by existing object slot,
   with a shared specification index and per-object rank. Resolve a
   derived definition in its declaring environment, then check member
   accessibility. Copy needed selector spellings into summary-owned
   storage before releasing the view. A token span alone cannot outlive
   it. Add result links after the object path works.

On GNU Fortran 16 here, ``storage_size`` gave 16 bytes for ``object_info``,
28 for ``entity_ref`` and 96 for the expression ``type_fact`` including
its inline kind string. These exclude separately allocated storage.
Avoid copying the latter into every project slot. Measure the optional
tables on typed queries, especially FMS's repeated includes. Keep the
structural index and consumers needing only declaration spans independent
of project typing.

Local query implementation
~~~~~~~~~~~~~~~~~~~~~~~~~~

``symbols::facts_for(view, items, ref)`` now reads an explicit declarator
on demand. The caller keeps the ``entity_ref`` for identity and scope.
The result contains the category, type-name token or intrinsic kind
information, effective shape span and rank. Selector expressions retain
their token spans; the expression renderer still uses only simple kind
names and literals. All indices refer to the supplied view.

Reference binding uses ``declared_shape`` alone. This lets an assumed-rank
dummy with ``(..)`` supply evidence of data syntax even though its rank is
unknown. Expression typing uses the full query and resolves a derived
name in the declaring scope. A reference obtained from the local name
index carries the shape supplied by a separate DIMENSION, ALLOCATABLE,
POINTER or TARGET statement. A direct ``declared_entity`` inquiry
describes just the type declaration.

Optional project facts
~~~~~~~~~~~~~~~~~~~~~~

``summarize(view, file, ok, types=.true.)`` retains declared types for
the unit's existing object slots. For project-owned includes, call
``compose_includes`` first and summarize the joined view if present.
The separate header merge used for annotations has independent token
numbers; combining it with typed sites is rejected.

The optional table uses four integers per slot: category, rank, kind
and declaration type site. A separate shape contributes rank whether
it precedes or follows the type declaration. The declaring unit owns
a pool of symbolic selectors; multi-token selectors use a space between tokens. Default
kind and double precision have distinct markers. No selector is evaluated.

After ``collect_project``, query ``units(owner)%type_of(slot)`` with
the linked object's owner and slot. Retain that owner as the environment
for the returned selector. A derived object's ``definition`` is the
project unit of the type, or zero if unresolved. Each link resolves
the shared declaration site independently, so reusing a summary without
its former provider cannot retain a stale target.

A serial native probe composed includes, discarded the views, linked
with ``bindings_only=.true.`` and queried every object. On configured
MOM6 it found definitions for 6,660 of 7,362 derived objects and traced
``ale_init``'s ``GV`` to ``verticalGrid_type`` and its scalar real
``H_subroundoff``. These counts are per object, not expression coverage.
Median elapsed time over five runs went from 233 to 258 ms and peak RSS
from 19.9 to 21.7 MiB with typed summaries and queries enabled. The
same comparison on all 260 FMS files was 258 to 268 ms and 39.9 to
40.9 MiB. These timings include file analysis and linking; the structural
index does not request these tables.

Imported objects in expressions
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For directories and multiple files, ``tag --types`` requests declaration
summaries without collecting executable call sites. ``project_lookup``
owns linked units and the import cache, borrowing the file summaries and
external group. A serial reader reconstructs one view at a time, checks
its snapshot and maps scope openings to linked units. An incomplete
summary supplies no project scopes. Ordinary local analysis can still
run on that file.

The reader queries base names as needed, including bare variables,
declaration bounds and ASSOCIATE selectors. Member names stay in the
component lookup path. Explicit USE lists block host fallback during
local analysis too. The import scope determines whether a nested BLOCK
hides an associate name. The defining unit accompanies a symbolic kind
so equal spellings from unrelated providers do not establish equal kinds.
This is conservative: proving equivalence of two selectors that refer
to the same parameter through different modules remains separate work.

Components of imported types
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``project_lookup%select_view`` indexes linked type definitions by
declaration statement for the active snapshot. Multiple declarators
share that index and retain their individual ranks. A local type token
still supplies the displayed spelling, including a USE rename. When
the local definition agrees with the project link, the reader can
continue using its original declaration spans.

For other linked definitions, each component lookup searches only the
declared type's object slots. Access to a private member requires a scope
inside the defining environment. A type specification on a component
is resolved in the enclosing scope, so ``type(box) :: box`` works.
Subscripts apply to their own part before its rank is combined with
the rest of the chain. Inheritance and dynamic dispatch remain open.

To reproduce the original MOM6 example with just the two relevant
modules, run from the repository root::

    src=samples/mom6/src
    build/flint tag --types -L 264 -I "$src/framework" \
        -I samples/mom6/config_src/memory/dynamic_symmetric \
        "$src/ALE/MOM_ALE.F90" "$src/core/MOM_verticalGrid.F90"

Both occurrences of ``GV%H_subroundoff`` now report scalar default real.

Phase 3 review: remaining unknowns
----------------------------------

At ``e5139b1``, configured MOM6 (``a90e165cf``) has 225,572 parsed
expression regions across 247 files. Of these, 20,718 have an unknown
root category (9.2%). All extracted regions parsed. Region extraction
itself reported 1,993 partial and 5,247 unsupported statements; those
counts cannot tell us how many expressions were missed.

To capture the trees, use the paths from the preceding example::

    build/flint tag --types --json -I "$src/framework" \
        -I samples/mom6/config_src/memory/dynamic_symmetric \
        --exclude "$src/parameterizations/CVmix" "$src" > mom.jsonl

For each expression inspect ``tree.nodes[tree.root - 1]``. To distinguish
calls from subscripts, a temporary instrumented build queried ``resolve``
in the active linked scope with ``called=.false.`` for parenthesized
names. Bare names omitted ``called``. The probe also collected EXTENDS
sites and searched ancestor object slots from the preceding part's
linked definition. Its typed JSON matched the ordinary build byte for
byte. The binding breakdown requires that extra probe; the JSON alone
gives the root shapes.

=============================  ======  =====================================
Unknown root                    Count  Breakdown
=============================  ======  =====================================
Parenthesized reference        11,898  8,421 intrinsic; 2,480 function;
                                       306 interface; 688 opaque; 3 unbound
Bare name                       2,279  1,977 opaque; 156 procedure;
                                       141 unbound; 5 indirect
Component                         566  136 ancestor matches; 312 possible
                                       calls; 118 without a linked base
Other expression                5,975  Includes 1,218 concatenations,
                                       725 products and 661 logical ANDs
=============================  ======  =====================================

What the counts mean
~~~~~~~~~~~~~~~~~~~~

* **Intrinsic signatures first.** 13,440 unknown roots contain at least
  one unknown intrinsic reference, including the 8,421 direct roots.
  ``present`` (1,878), ``associated`` (1,340) and ``allocated`` (615)
  alone account for 3,833 direct roots and occur in 4,797 distinct
  unknown roots. Start with scalar default logical results after checking
  binding and argument form. Test shadowing, explicit INTRINSIC, renamed
  imports and opaque providers. Containment counts overlap and do not
  predict how many enclosing expressions will become known.
* Next consider ``trim`` (487 direct roots), ``size`` (270) and elemental
  ``max`` and ``min`` (1,789 combined). Keep category, kind and rank
  independent. Respect keyword arguments, array arguments and symbolic
  KIND selectors. All 1,114 direct ``null`` references lack MOLD; leave
  them open without contextual information.
* **Declared function results second.** ``register_diag_field`` accounts
  for 1,111 direct roots and has an integer prefix
  (``MOM_diag_mediator.F90:2250``). Capture both prefix types and explicit
  result declarations, including rank. Inside ``real function x``,
  ``Recon1d_type.F90:215`` reads the result variable ``x``. A bare
  procedure passed as an argument needs different treatment. Keep generic
  selection separate: ``register_scalar_field`` alone contributes 139
  interface references.
* **Project boundaries matter.** ``FATAL``, ``WARNING`` and ``NOTE``
  account for 1,652 bare roots. ``MOM_error_handler`` re-exports them
  from ``MOM_error_infra`` outside the selected tree. The FMS2 variant
  in turn imports them from ``mpp_mod``. Adding signatures cannot supply
  missing provider declarations.
* **Inheritance and dispatch have different costs.** Of 136 ancestor
  matches, 10 were marked private and need access checks. All 312
  misses with a linked base ended in parentheses. These are candidates
  for type-bound calls, including deferred ``f`` and ``dfdx`` on
  ``class(Recon1d)``. The syntax alone cannot prove dispatch. Polymorphic
  bases overlap these groups.

Cross-checks
~~~~~~~~~~~~

LFortran integration tests (``b97b238a63``, ``--no-standard``, excluding
the fixed-form ``lapack_02.f90`` and ``fixed_form_empty_01.f90``) had
62,003 unknown roots among 220,960 parsed regions, plus 261 parse
failures. Of 29,716 unknown reference roots, 6,272 began with ``any``
and 1,515 with ``size``. These are spelling counts. Include reductions
with and without DIM in the intrinsic tests.

For a small correctness check, four known MOM6 roots each were sampled
from names, references and components. All twelve agreed with their
declarations and subscripts on category and rank. Examples include
``Igl(2:kc)`` (rank-one real, ``MOM_wave_speed.F90:803-804,1297``),
``CS%diag`` (scalar ``diag_ctrl``, ``MOM_tracer_hor_diff.F90:84,747``)
and ``G%isd`` from the expansion of ``SZI_(G)`` at
``MOM_tracer_advect.F90:474`` (scalar integer, ``MOM_grid.F90:39``).
This check did not validate kind equivalence or operator resolution.

Intrinsic binding and result characteristics
---------------------------------------------

The follow-up to ``0ceb58c`` separates three questions for each
parenthesized reference:

* Which name does the designator denote? ``resolve_intrinsic`` checks
  local and linked scopes and returns the generic name when supported.
  A missing wildcard provider can hide an implicit intrinsic. Cached
  module exports retain this uncertainty, including through re-exports.
* What is known about the value? ``intrinsic_result`` matches actual
  arguments and computes category, kind and rank independently. For
  example, ``null()`` has a known binding and context-dependent result.
  ``int(z'ff')`` has a scalar integer result without requiring a numeric
  interpretation of the bit string.
* Which occurrence owns the binding? ``bind_references`` initializes
  a parallel array of bindings for the current tree. ``infer_types``
  refines that array in place. Copying ``type_fact`` through a group or
  ASSOCIATE selector never transfers the procedure binding. In
  ``associate (v => abs(a))``, ``v(1)`` refers to data.

Kind spelling and identity also differ. A symbolic selector on a local
declaration, literal or conversion is looked up in its own lexical
environment. Negative IDs identify local scopes, positive IDs identify
linked providers, and zero needs no scope. When a block redeclares
``wp``, the host variable and ``real(1,wp)`` can have different kinds
despite identical spelling. The analysis does not evaluate the two
parameters or order their precision.

Declared function results
-------------------------

``symbols::function_header`` reads the prefix and RESULT suffix without
searching inside dummy lists, BIND clauses or nested kind selectors.
An explicit result declaration uses the ordinary object lookup. A type
prefix supplies a result variable in the function's scope. Project
summaries use the same selector pool and derived-type links for these
objects as for other declarations. The function stores a result slot
after its declarations have been collected.

The binding for a call carries either a local function opening or a
linked function ID. Its result object is separate. This distinction
allows a call to ``make`` to return a derived object whose components
can be queried through an ASSOCIATE name. Reading the result variable
in the body does not create a recursive call. The elemental rank rule
applies to the call only.

For a project example at MOM6 revision ``a90e165cf``::

    src=samples/mom6/src
    build/flint tag --types -L 403 -I "$src/framework" \
        -I samples/mom6/config_src/memory/dynamic_symmetric \
        "$src/ALE/MOM_ALE.F90" "$src/framework/MOM_diag_mediator.F90"

``register_diag_field`` has a scalar integer result from its prefix at
``MOM_diag_mediator.F90:2250``. The call can carry that fact even when
some argument types are unknown. A matching global spelling alone
does not establish a target. Generic selection, procedure pointers
and dynamic dispatch require further resolution.

Coverage after the frontend refactor
------------------------------------

At ``0228060``, Flint identified a category for **96.96% of parsed
MOM6 roots**, up from 90.8% at ``e5139b1``. The number of unknowns fell
from 20,718 to 7,305 while the number of extracted regions grew from
225,572 to 240,567. The populations changed; the difference cannot be
attributed to a single pass. All 168,482 emitted MOM6 statements now
report complete region extraction.

Reproduce the review
~~~~~~~~~~~~~~~~~~~~

From the repository root, with the sample trees installed::

    make -j6 cli
    python tools/corpus.py --semantic --review > coverage.jsonl

Use ``--corpus mom6`` for one project, or ``--stdlib /path/to/generated/stdlib``
to reuse a generated tree. The survey streams ``tag --kind-values``.
It uses the ordinary value regions; ``--access`` also requests assignment
targets and other sites and would change the denominator.

* MOM6 ``a90e165cf``: ``src`` with ``framework`` and the dynamic symmetric
  memory include directory, excluding CVmix. No external FMS provider.
* LAPACK 3.12.0: ``SRC`` including ``DEPRECATED``, without BLAS or INSTALL.
* LFortran ``b97b238a63``: ``integration_tests`` with ``--no-standard``,
  excluding ``lapack_02.f90`` and ``fixed_form_empty_01.f90`` as before.
  The fixtures have no common CPP configuration.
* stdlib ``7aee5222``: rank-4 generated Fortran, with ``include`` on the
  search path. Each directory is a separate project in the main tables.
* Flint: ``src`` with the same CLI used for the other projects.

The tables below retain the historical inputs. The current
`corpus command <cli.rst#native-corpus-comparison>`_ separates LFortran
fixed-form groups, restores the two previously excluded fixed-form
programs, enables conditional OpenMP source in the free-form group
and drops experimental template and walrus tests. Compare like inputs
when measuring changes in parser coverage.

Recognition and parsing
~~~~~~~~~~~~~~~~~~~~~~~

``Files`` counts distinct paths in the statement stream. ``Partial`` and
``Unsupported`` refer to statement-level expression extraction. ``Unread``
counts extracted regions with no parse tree. A complete statement can
have no expressions, and a partial one can still supply useful regions.

.. csv-table::
   :header: Project, Files, Statements, Partial, Unsupported, Regions, Unread

   MOM6, 247, 168482, 0, 0, 240567, 0
   LAPACK, 2133, 272240, 0, 0, 423734, 0
   LFortran, 8543, 329811, 9, 2448, 291088, 160
   stdlib/src, 203, 385433, 0, 0, 519521, 0
   stdlib/test, 92, 44559, 0, 0, 69257, 0
   stdlib/example, 357, 5080, 0, 0, 4445, 0
   Flint, 90, 22440, 0, 8, 21531, 0

All eight unsupported Flint statements are INCLUDEs. In LFortran,
2,009 unsupported statements are in ``template_*`` fixtures. The 160
unread regions span 59 files: 86 in ``template_*``, 52 in ``cpp_pre_*``,
14 in ``fixed_form_*`` and eight elsewhere. These are filename groups.
For example, ``cpp_pre_01.f90:7`` contains a C comment and
``template_contains_order_01.f90:32`` uses braces for instantiation.
Inspect extension syntax, preprocessing and source form before attributing
the failures to the Fortran 2023 expression grammar.

Counting compact output lines previously gave 291,109 LFortran regions.
The extra 21 lines are embedded newlines in token spellings, including
``cpp_pre_121.f90:4``. Both survey modes now count structured records.
These measures cannot detect missing operands in a supposedly complete
statement or establish conformance to all 502 productions.

Binding and inference
~~~~~~~~~~~~~~~~~~~~~

Each parsed expression contributes one root. ``Known`` is the percentage
with a known category. ``No rank`` counts known-category roots with no
reported rank. ``No kind`` counts known intrinsic categories with no
reported kind. These columns can overlap. A symbolic kind counts as
reported without evaluating it or proving equivalence.

.. csv-table::
   :header: Project, Parsed, Unknown category, Known, No rank, No kind

   MOM6, 240567, 7305, 96.96%, 38, 146
   LAPACK, 423734, 4516, 98.93%, 12826, 18362
   LFortran, 290928, 36368, 87.50%, 1021, 2145
   stdlib/src, 519521, 23550, 95.47%, 1741, 30921
   stdlib/test, 69257, 17524, 74.70%, 14, 894
   stdlib/example, 4445, 1210, 72.78%, 0, 2
   Flint, 21531, 1516, 92.96%, 8, 49

The next table counts **all reference nodes** after inference, including
nested nodes. The last two columns restrict the count to reference roots
with unknown category. ``Unresolved`` is the CLI's fallback label; it
does not distinguish ambiguous names, missing providers, constructors,
indirect references or other unsupported cases. Bare names have no such
label. These numbers cannot be compared directly with the earlier
instrumented resolver breakdown.

.. csv-table::
   :header: Project, References, Unresolved, Unknown reference roots, Of those unresolved

   MOM6, 65272, 9873, 2804, 1637
   LAPACK, 117473, 19298, 2389, 2178
   LFortran, 101774, 35497, 15703, 14575
   stdlib/src, 155251, 20580, 9691, 9440
   stdlib/test, 29454, 19459, 8735, 8715
   stdlib/example, 1149, 986, 691, 687
   Flint, 6556, 2454, 552, 535

Project boundaries and spot checks
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Selecting stdlib source, tests and examples together reduced unknown
test roots from 17,524 to 10,744 (15.51%) and example roots from 1,210
to 969 (21.80%). The source count stayed at 23,550. Region totals were
unchanged. Reproduce with a generated tree, grouping records by directory::

    build/flint tag --types --json -I "$root/include" \
        "$root/src" "$root/test" "$root/example" > linked.jsonl

In isolation, 2,864 unknown test roots were unresolved references
spelled ``allocated``. Missing wildcard providers can hide an intrinsic.
Preserve that uncertainty when the selected inputs do not resolve it.

On MOM6, ``MOM_ALE.F90:403`` reports a scalar default integer for
``register_diag_field``. The check at ``MOM_tracer_hor_diff.F90:747``
still gives scalar ``diag_ctrl`` for ``CS%diag``. The expansion at
``MOM_tracer_advect.F90:474`` gives scalar integers for all four grid
bounds. These checks sample known answers; the percentages measure
availability, not correctness.

What to tackle next
~~~~~~~~~~~~~~~~~~~

1. **Model intrinsic module entities symbolically.** Generated
   ``stdlib_kinds.f90:5`` imports ``int8``, ``int16``, ``int32`` and
   ``int64`` from ``iso_fortran_env``. These spellings account for
   4,472 unknown bare roots in stdlib source. Flint itself has 209
   ``output_unit`` and 47 ``error_unit`` unknown bare roots. Start with
   scalar integer named constants, test ONLY, renames, re-exports and
   shadowing, and leave processor-dependent values unevaluated.
2. **Extend intrinsic signatures after checking binding.** Among unknown
   roots, unresolved ``merge`` occurs in 2,595 stdlib source expressions,
   ``sum`` in 1,907 LFortran expressions and ``len`` in 1,408. For LAPACK,
   ``dble`` occurs in 1,010, ``conjg`` in 846 and ``dconjg`` in 600.
   Counts include nested references once per spelling per root, overlap,
   and do not guarantee a result. Test elemental rank, optional DIM,
   mixed kinds and locally declared names.
3. **Check typed EXTERNALs before assuming a subscript.** Of 12,826
   LAPACK roots with known category and missing rank, 8,428 are references;
   3,167 of those are spelled ``lsame``. In ``DEPRECATED/cgegs.f``,
   lines 263 and 266 declare LSAME logical and EXTERNAL. Line 275 reports
   logical, unresolved, with no rank even when its implementation is added::

       build/flint tag --types --json -L 275 \
           samples/lapack/SRC/DEPRECATED/cgegs.f samples/lapack/BLAS/SRC/lsame.f

   ``function_call`` currently returns early for a known base category.
   Check explicit procedure evidence separately from array and substring
   selection. A type declaration on its own cannot decide the binding.
4. **Separate inherited data from type-bound calls.** MOM6 has 598 unknown
   component roots: 235 end in names and 363 in parenthesized references.
   ``Recon1d_type.F90`` declares ``n`` at line 18 and deferred ``f`` and
   ``dfdx`` at lines 36 and 38. Check ancestor visibility and declared
   interface results independently of dynamic dispatch. Parentheses
   alone also occur on array components.

Keep contextual results and absent providers separate. Of MOM6's 1,165
unknown reference roots bound to intrinsics, 1,114 are ``null``. A call
such as ``NULL()`` at ``MOM_ALE.F90:80`` needs context. Another 1,657
unknown bare roots are spelled ``FATAL``, ``WARNING`` or ``NOTE``.
``MOM_error_handler.F90:9`` imports these from ``MOM_error_infra``
outside the surveyed tree. Guessing from the spelling would obscure
which declarations the project actually supplies.

Intrinsic module parameters
---------------------------

Compared with ``8ee9867``, the same external projects gave the following
counts after resolving intrinsic module parameters and applying procedure
scope to header expressions. Statement extraction and parse totals were
unchanged. Run ``python tools/corpus.py --semantic --review`` as above.

.. csv-table::
   :header: Project, Unknown before, Unknown after, Known category after

   MOM6, 7305, 7092, 97.05%
   LAPACK, 4516, 4508, 98.94%
   LFortran, 36368, 32646, 88.78%
   stdlib/src, 23550, 18655, 96.41%
   stdlib/test, 17524, 17246, 75.10%
   stdlib/example, 1210, 1165, 73.79%

The catalog covers 36 integer constants from ``iso_fortran_env`` and
29 integer and eight character constants from ``iso_c_binding``. Each
has an identity independent of its local spelling. For example, inspect
the result selector of ``is_terminal`` in Flint itself::

    build/flint tag --access --json -L 38 src/cli/cli_options.f90

The interface body imports ``c_int`` from its host. The prefix selector
reports ``iso_c_binding::c_int``, a scalar default integer. No numerical
kind value is required. Intrinsic procedure signatures remain the next
priority; the catalog does not describe procedure results.
