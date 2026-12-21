Native frontend review: where expression types come from
========================================================

Review baseline: ``fdf6947``. The examples and measurements below describe
that revision. The experimental type pass now handles ASSOCIATE shadowing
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

* ``src/cli.f90`` requests project summaries for selected formatting
  rules. ``tag_source`` in ``src/tag.f90`` builds a file-local name table.
  The ``-L`` filter selects output after classification.
* ``bind_references`` in ``src/expressions.f90`` can accept a checked
  binding map. It annotates bare names with lists. The independent
  ``infer_types`` pass in ``src/expression_types.f90`` follows local and
  host declarations. Its ``declared`` routine correctly starts type
  lookup in the declaring scope, but ``definition`` is a local statement
  number. There is no way to follow it into another file.
* ``summarize_source`` in ``src/project.f90`` records a site of form
  ``T`` for a declared type name when navigation is requested. The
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
