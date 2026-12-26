Fortran grammar and feature history
===================================

The `grammar inventory <grammar.csv>`_ lists the 502 distinct numbered
syntax rules in `J3/24-007 <https://j3-fortran.org/doc/year/24/24-007.pdf>`_,
the Fortran 2023 working document. The first three describe notation.
Rule numbers are specific to this edition. A rule can span several
editions of the language: for example, R1130 includes both the 2018
locality specifiers and the 2023 REDUCE specifier.

Subclause 4.1.1 calls these **syntax rules** and describes the variant
of Backus–Naur form used to write them. In grammar terminology they
are also called productions. The identifiers and rule names come from
the draft. Flint supplies the ``review`` column:

* ``notation``: a convention for reading other rules.
* ``partial``: some structure represented by the frontend, for example
  expression trees, argument spans, declarations or construct pairing.
  Alternatives and context restrictions still need review.
* ``structure``: a dedicated structural inquiry with independent tests.
  The expression reader reports the parse of each operand separately.
* ``context``: the syntax is shared with another production. Deciding
  which applies needs additional facts, some of which remain unavailable.
* ``runtime``: R1323 describes hexadecimal digits in an I/O field.
  The source contains a Z edit descriptor; the field is produced at run time.

These are review notes, not a conformance score. To reproduce the rule
list, use ``pdftotext -layout`` on the linked PDF, match lines beginning
with a line number followed by ``R`` and a rule number, the rule name
and ``is``, and deduplicate by rule number. Clause 5 repeats some rules.
Constraints (``C`` numbers), prose restrictions, deleted syntax and
extensions require separate tests. All entries have had a first review.
The many partial entries include both untested alternatives and syntax
represented only by a larger enclosing record.

Analysis stages
---------------

Consider ``a(i) = 2`` with a local declaration ``integer :: a(4), i``.
Each stage answers a different question about the same source:

1. **Recognize.** ``idx%build`` classifies the statement as
   ``stmt_assignment`` and records the enclosing scope. ``idx%regions``
   with ``access=.true.`` includes the whole left side.
2. **Parse.** ``idx%parse`` builds a reference node for ``a(i)``.
   Parentheses alone leave the distinction between an array reference
   and a procedure reference open.
3. **Bind.** ``idx%bind`` uses local declarations and associations to
   mark that reference as data in ``bindings(tree%root)%kind``.
   This preliminary classification can remain unknown.
4. **Infer.** ``idx%infer`` returns a scalar integer fact for the array
   element. It can refine bindings using types and project information.
   The declaration link belongs to the reference node in ``bindings``.
5. **Effects.** ``idx%effects`` classifies the name ``a`` as a write and
   its selector ``i`` as a read. ``idx%dependencies`` collects occurrences
   across the statement and optionally tracks earlier writes.

For a loaded ``analysis_file`` named ``file``, a ``semantic_index``
named ``idx`` (both declared with ``target``), and statement number ``s``::

    use flint_semantics, only: region_list, expression_tree, type_fact, reference_binding
    use flint_statements, only: stmt_assignment
    type(region_list) :: regions
    type(expression_tree) :: tree
    type(type_fact), allocatable :: facts(:)
    type(reference_binding), allocatable :: bindings(:)
    integer, allocatable :: access(:)
    logical, allocatable :: selectors(:)
    integer :: k

    call idx%build(file)
    if (idx%items(s)%kind == stmt_assignment) then
        call idx%regions(s, regions, access=.true.)
        do k = 1, regions%count
            associate (r => regions%items(k))
                call idx%parse(s, r, tree)
                if (tree%root == 0) cycle
                call idx%bind(s, tree, bindings)
                call idx%infer(s, r, tree, facts, bindings, resolve_data=.true.)
                call idx%effects(tree, bindings, r%role, access, selectors)
            end associate
        end do
    end if

Stop at the stage needed. ``idx%build(file,trees=.false.)`` skips name
preparation and still allows explicit parsing in the primary view.
``idx%build(file,types=.false.)`` prepares names for binding. Use the
default build for inference; request ``resolve_data=.true.`` for data
declaration links. With trees enabled, parsing translates primary regions
to the composed context when includes participate.

Keep the same index, statement and region throughout. The caller owns
the tree and result buffers. Only entries ``1:tree%count`` are current
after a successful parse and the corresponding stage. A zero root means
there is no tree to analyze. ``idx%expression`` runs the same sequence
and requests data links automatically when access arrays are supplied.

After inference, ``bindings(i)%module_parameter()`` returns the qualified
name of a recognized intrinsic module constant or a blank string. For
an array reference use the reference node's binding. The name survives
USE renaming and project re-exports. No declaration token is synthesized.
The type of a kind parameter such as ``real64`` is default integer;
``real(real64)`` retains its written selector.

Stage ownership and lifetime
~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The file owns the primary source and any composed include view. The
index borrows the file and optional project lookup. Keep those owners
alive and unchanged for the lifetime of the index. Rebuild the index
after a reload. The stages share token numbers only within a view.

* **Recognize** stores statement records in the index. The caller owns
  the region list. Its spans refer to primary tokens and its entries
  expire when the list is reused. Check expression coverage separately
  from statement recognition.
* **Parse** replaces the contents of the caller's tree. Later stages
  accept it with ``intent(in)``. Node tokens refer to the index's active view.
  A successful parse consumes the region; it does not establish legality.
* **Bind** reads the index's local declarations and name visibility
  intervals. It allocates or reuses ``bindings`` and initializes its
  first ``tree%count`` entries, clearing earlier declaration links.
  With ``types=.false.``, building the index records associate names and
  loop indices without inferring selector types or allocating alias facts.
* **Infer** reads the tree, refines ``bindings`` in place and writes
  ``facts``. A typed build also prepares selector facts once per file.
  For ``associate (x => a, y => x)``, both selectors see the enclosing
  scope. A nested header can see the new ``x``. Unresolved facts remain
  unknown.
* **Effects** reads the tree, refined bindings and region role. Access
  modes and selector flags belong to the caller. They describe direct
  syntactic uses. Previous-write tracking belongs to a separate
  ``dependency_cursor`` and requires a forward pass in one file.

Call ``idx%bind`` before each independent inference, including after
reusing a tree for another parse. To retain two sets of results for the
same parse, pass separate binding and fact arrays. The index checks
buffer capacity but cannot detect an array from a different expression
of the same size. A failed parse leaves no valid result entries.

For binding alone, declare ``integer, allocatable :: kinds(:)`` and use
``call idx%bind(s, tree, kinds)``. This stores one integer per node.
``kinds(i)`` equals the preliminary ``bindings(i)%kind``. If you later
need inference, bind the same tree into full records first.

Native code can test ``regions%complete()`` or compare ``regions%coverage``
with ``coverage_complete``, ``coverage_partial`` or ``coverage_unsupported``.
Compare ``tree%status`` with ``parse_complete``, ``parse_unsupported`` or
``parse_depth_limit``. These fields now hold integers. Import the constants
from ``flint_semantics``. Use ``coverage_label(regions%coverage)`` and
``parse_label(tree%status)`` for the text shown by the CLI.

``fact%kind`` retains the selector text or display label. Use
``fact%kind_form`` to distinguish ``kind_default``, ``kind_double``,
``kind_explicit`` and ``kind_unknown``. For example, ``real(default)``
has an explicit selector named ``default``. A plain ``real`` declaration
has default kind. Flint cannot assume the named constant's value. When
constructing a fact directly, use ``call fact%set_kind(kind_default)``
or ``call fact%set_selector('wp', owner)``. ``call fact%copy_kind(other)``
copies the form, spelling and owner together.

Where the frontend reads source
-------------------------------

Use ``flint_semantics`` for the inquiries below. The following internal
modules identify where to change a reader or trace a result:

* ``macro_records`` stores definition history and include checkpoints.
  ``macro_definitions`` indexes that history and compiles replacement
  bodies on demand. ``expansion`` writes the resulting tokens into a
  ``semantic_source``. Its storage and occurrence inquiries live in
  ``semantic_views``, so readers can work without an expansion workspace.
* ``program_units`` pairs scanner events. ``statement_heads`` recognizes
  labels, construct names and actions. ``syntax`` combines those results
  with declarations to classify statements and track scopes. Its
  ``may_execute`` flag marks candidates for executable reference scans.
  It is conservative for unknown statements; the one-character ``tag``
  is for display.
* ``header_syntax`` supplies the headers returned by ``idx%header`` and
  the unit and procedure prefixes in ``idx%form``. It delegates function,
  subroutine and ENTRY syntax to ``procedure_headers``. A possible
  statement function needs the surrounding statements too:
  ``scope_syntax`` checks preceding declarations and execution boundaries
  and returns the closing token of the dummy argument list.
* ``statement_forms`` and ``execution_forms`` use ``form_model`` to record
  ordered grammar parts. ``declaration_regions`` and ``expression_regions``
  collect expression spans in ``region_model``. Both paths use the same
  construct readers. For example, ``control_syntax`` finds an implied DO
  variable once per inquiry; the form reports its token and each enclosed
  expression records that token as its ``implied_index``.
  Use ``regions%complete()`` to check whether collection found all
  expected boundaries. The ``coverage`` field distinguishes partial
  results from unsupported statements.
* ``declared_types`` reads declaration facts, ``symbols`` indexes visible
  names and ``binding_maps`` projects occurrence bindings onto physical
  source ranges.
* ``intrinsic_catalog`` owns the native callable names in ``intrinsics.inc``.
  The formatter asks whether a name is listed. The linker also uses its
  procedure family. Expression inference checks visibility before applying
  a modeled entry's argument form, checker and result rule. The optional Python
  frontend maintains its own list.
* ``procedure_interfaces`` defines the interface records owned by typed
  local indexes and project summaries. Its ``interface_reader`` submodule
  collects dummy characteristics from classified headers, declarations
  and separate attribute statements. ``procedure_resolution`` selects
  among visible candidates for function references, CALL and defined
  assignment. ``procedure_checks`` separates type, kind and rank
  applicability from the checks on a selected specific.
* ``argument_association`` maps positional and keyword actuals to
  caller-owned slots. Declared interfaces size these by the dummy count;
  intrinsics retain fixed storage and their own alternative forms.
  For ``size(kind=4,array=a)``, ``intrinsic_arguments`` records the nodes
  for ``a`` and ``4`` in slots one and three, leaving DIM absent.
  ``argument_checks`` compares the associated operands against a list
  of dummy requirements. It uses the same category and rank comparisons
  as grammar sites, plus attributes recorded during inference.
  ``intrinsic_checks`` supplies the list and checks relationships such
  as DIM against the rank of ARRAY. ``intrinsic_types`` describes a
  scalar integer with the written kind selector. An argument matching failure leaves the intrinsic binding
  intact, marks the arguments invalid and leaves the result unknown.

The comparison accepts node indices in dummy order, so it can also test
requirements on a candidate procedure without knowing its name. Selecting
a specific procedure from a generic interface is a separate step. Only
the characteristics allowed for generic resolution can distinguish
candidates; a runtime constraint such as the value of DIM cannot.

To model an existing spelling, move its entry from the listed range to
the modeled range in ``src/intrinsics/intrinsics.inc``. Keep each range sorted.
Reuse argument forms, checks and result rules independently. Catalog indices
can change when entries move. Update the `semantic inventory
<semantic-completeness.rst>`_ and run ``make check check-integration``.

To inspect both descriptions of a statement in Flint's own source::

    build/flint tag --grammar --access --json src/syntax/declaration_regions.f90

Tracing a decision through Flint
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Consider ``y = max(0.0, x)``. The parser can record the name and two
arguments before Flint knows whether ``max`` is a function or an array.
The answer depends on what the surrounding program declares. For
example, a module might export a function under the local name ``max``.
An unavailable module can leave that question open.

Run these commands from the repository root to follow the implementation::

    build/flint callers project_resolution::resolve src
    build/flint calls project_resolution::resolve src
    build/flint calls expression_types::infer_types::evaluate src
    build/flint callers expression_results::include_rank src

The first two commands show where a linked project looks up a name.
The call graph, typed inquiries and module re-exports share the search
through local declarations, imports and enclosing scopes. The form of
the reference matters: an external subroutine named ``max`` can supply
``call max(...)`` without taking over the function in the assignment.
Single-file analysis uses the local scope index and does not require a
project link.

The last two commands show how Flint combines what it learned. If the
standard MAX is visible and ``x`` is a default real vector, the scalar
``0.0`` expands to the vector's rank. The rank check is shared with
elemental functions declared in the project. It needs only the argument
ranks. It never searches scopes or changes the source tree.

For a similar distinction at statement level, run::

    build/flint callers scope_syntax::statement_dummy_end src

Both callers need the prefix ``f(i) =``. The name index uses it to
avoid assuming an intrinsic of the same name. The header reader also
checks for a right-hand side, a preceding array declaration and the
start of executable code before reporting a statement-function candidate.

Statement forms and scope parts
-------------------------------

For a built ``semantic_index`` named ``idx`` and primary statement
number ``s``, the following inquiries work with trees disabled::

    use flint_semantics, only: statement_form, scope_parts, array_spec, &
        expression_requirement, region_list
    type(statement_form) :: f
    type(scope_parts) :: layout
    type(array_spec) :: shape
    type(region_list) :: regions
    type(expression_requirement) :: expected

    call idx%form(s,f)
    call idx%parts(s,layout)
    call idx%shape(s,1,shape)
    call idx%regions(s,regions)
    if (regions%count > 0) call idx%requirement(s,regions%items(1),expected)

``f%parts(:f%count)`` describes attributes, entities, bindings, generic
specifications, initializers and other operands. Each part carries a role,
a rule number where applicable, and inclusive primary semantic token
spans ``tokens`` and ``value``. For example, ``extends(base)`` retains
the whole attribute and the parent name separately. Zero means absent.
``f%rule == 0`` means there is no dedicated statement form here. A
construct link may still be present. ``complete`` indicates that the
reader found the boundaries it expects. It does not check every grammar
alternative, attribute combination or ordering constraint.

``f%link`` gives opening and closing statement numbers, name tokens
and the enclosing target of EXIT or CYCLE where known. Check ``matches``
separately for a missing target or inconsistent name. This uses the
existing construct pairing. It cannot repair unmatched terminators or
prove that a transfer of control is permitted.

On a scope opener, ``layout`` contains inclusive **statement** ranges.
The specification includes its implicit part, and subprograms or bindings
include CONTAINS. Nested constructs stay inside their parent's range.
R504–R514, R1109, R1407 and R1502 describe groupings of statements;
the ranges do not enforce the order of every statement in a group.
Statement-function candidates and unresolved includes can make a
boundary ambiguous. Inspect ``layout%ambiguous`` and ``layout%complete``.

For a low-level ``declaration`` record ``d``, each ``d%attributes(i)``
retains its token span and a classified ``kind``. Use ``d%has(attr_intent)``
to test for an attribute. The entity inquiries ``d%entities(k)%shape()``
and ``%coshape()`` return only the bounds written on that entity.
``d%shape(k)`` and ``d%coshape(k)`` also consider shared DIMENSION and
CODIMENSION attributes. For example, in ``real, dimension(n) :: a, b(2)``,
the first entity has no inline shape and inherits ``(n)``; the second
has ``(2)``. For ``character :: x*(n+1)``, ``d%entities(1)%length_spec()``
returns the span of ``(n+1)``. An absent span has a zero first token.

Parenthesized intrinsic selectors (R706, R721–R722) supply the same
token spans to expression collection and kind inference. In
``character(min(9,8),ck)``, ``min(9,8)`` is the length and ``ck`` is
the kind. With ``character(kind=ck,len=n)``, the kind expression comes
first in the region list. Assumed and deferred lengths (``*`` and ``:``)
remain in the source without producing expression regions.

``shape`` describes the requested declaration entity, including an
inherited DIMENSION attribute. ``dims`` records written dimensions in
order, with lower and upper spans and colon or star tokens. Assumed rank
has rule 827 and zero written dimensions. A single star retains the
R825 ambiguity. A single pair of bounds may describe several dimensions:
``vector_rule`` gives the alternative R818 or R821 when applicable.
Allocation bounds also admit vector expressions (R937 and R939).

The rank inquiry uses the same structural reader. For ``real :: a([2,3])``
there is one written dimension, a rank-one bound expression, and a
rank-two entity. An empty integer constructor specifies rank zero.
Flint counts integer literals in direct constructors, including signed
values, nested constructors and the ``(/ ... /)`` spelling. It leaves
rank unknown for conflicting vector lengths and constructor items whose
size it cannot establish, such as an implied DO. It does not evaluate
bound values or processor kinds. Named vectors and array-valued function
results are not yet distinguished from ordinary scalar bounds.

Statement readers
-----------------

``idx%form`` and ``idx%regions`` use the same structural readers.
The form describes written syntax, including keywords, labels and
stars. Regions identify operands to parse as expressions. For example,
in ``call pool(i)%work(x=f(1,2),*10)`` the designator spans
``pool(i)%work`` and its value identifies ``work``. The first actual
argument spans ``x=f(1,2)`` and its value spans ``f(1,2)``. The
alternate return has a grammar part but no argument expression.

The readers operate on inclusive spans in one semantic view:

* ``action_syntax`` reads CALL, assignment, ALLOCATE, DEALLOCATE and
  NULLIFY. In ``allocate(pool(i)%a(0:n),stat=s)``, the allocation
  value is ``pool(i)%a``. Only the final group supplies bounds.
* ``specification_syntax`` separates IMPLICIT type selectors from
  letter ranges, DATA objects from values, and EQUIVALENCE sets from
  their objects. ``attribute_objects`` recognizes COMMON block prefixes
  and the shapes attached to individual names.
* ``io_syntax`` separates controls from transfer items. For example,
  ``write(*,fmt=fmt) x`` has two control parts and one output part.
  Only ``fmt`` and ``x`` supply expressions.
* ``image_syntax`` identifies positional operands, team associations
  and status options. ``control_syntax`` reads loop controls, branches,
  selectors, implied DOs, GO TO and STOP. ``concurrent_syntax`` owns
  the contents of concurrent headers and locality clauses.

For a single-line IF or WHERE, the form retains the action as a span.
Region collection follows the classified action to its own reader.
To inspect Flint's use of these readers from the repository root::

    build/flint callers action_syntax::read_call src
    build/flint callers control_syntax::read_control src
    build/flint tag --grammar --access --json src/syntax/regions.f90

Standalone array attributes
---------------------------

``idx%form`` reports the objects in DIMENSION, ALLOCATABLE, POINTER,
TARGET and CODIMENSION statements. Each ``object`` spans the name
and its suffixes; its ``value`` identifies the name. ``array_spec``
and ``coarray_spec`` parts span the contents of the parentheses and
brackets respectively. Bound expressions belong to the statement
where they are written.

For ``real :: a`` and ``dimension a(2,3)`` in either order, the
declarator inquiry describes the written type declaration. Binding
uses the separate shape in the same scope to recognize ``a(i,j)`` as
an array reference. Inference gives ``a`` rank two and retains the
name in ``real :: a`` as its declaration target. A coshape alone does
not contribute to rank.

An array specification in COMMON also contributes rank. In
``common /cache/ a(2,3), b`` only ``a`` receives a shape. The block
name is separate from the object list.

USE and IMPORT
--------------

``idx%form`` reports the module name, optional nature, ONLY delimiter
and list items of a USE statement (R1409). In ``use m, only: a => b``,
the rename spans ``a => b`` and its value spans ``b``. Without ONLY,
the rename excludes ``b`` from unrestricted lookup through this USE.
An empty ONLY list imports nothing. Generic specifications such as
``operator(+)`` and ``read(formatted)`` retain their grammar spans.
Their keywords do not introduce ordinary names. Resolving overloaded
operators and defined I/O remains separate.

IMPORT (R870) controls lookup in the host scope. Ordinary interface
bodies start with host access disabled; module procedure interfaces
inherit host access. ``import :: x`` makes ``x`` available in an
ordinary interface body. ``import, only: x`` restricts access to the
listed names, combining multiple ONLY lists in the same scope.
``import, none`` closes host lookup, while bare IMPORT and
``import, all`` open it. Local declarations and USE associations in
the current scope are considered before this check. Flint does not
diagnose conflicting IMPORT statements or enforce the restrictions
on shadowing an explicitly imported name.

Context and expression requirements
-----------------------------------

``expected`` records selected requirements on an expression region,
including category, rank, variable, constant and default-kind requirements.
The ``category`` and ``rank`` fields use integer codes from
``flint_semantics``. ``require_any`` means unconstrained in either field.
Categories are ``require_integer``, ``require_logical``, ``require_character``
and ``require_numeric``. Ranks are ``require_scalar``, ``require_array``
and ``require_scalar_or_vector``. Use ``requirement_category(expected%category)``
and ``requirement_rank(expected%rank)`` for labels.
Rule zero means no requirement was recorded. With inferred facts,
``expected%compare(facts(tree%root))`` returns ``agrees``, ``conflict``
or ``unknown`` for the available type and rank evidence. Check for a
parsed root first. Agreement cannot establish definability, constancy,
or the restrictions on a specification expression (R1029–R1032).

In particular, constructors (R756–R758, R764–R765, R770–R771) share
reference and keyword syntax with calls. A designator alone cannot
establish a constant subobject (R849–R850), a valid initial target,
or the distinction between procedure and data pointer association.
Likewise, internal files (R1203) and defined I/O dummy arguments (R1221)
need declarations and procedure context. Flint retains the written
operands when these distinctions remain unresolved.

DATA and I/O
------------

``call idx%regions(s,regions)`` exposes the sets of a DATA statement
(R840–R848). For example, ``data (a(i),i=1,n)/n*0/, b/1/`` has two
sets. Every region has a one-based ``data_set`` or zero outside DATA.
``data_repeat`` is the operand before the star, separate from
``data_value``. Counts are never expanded.

``regions%loops(:regions%nloops)`` lists DATA and I/O implied DOs
in opening order. Each ``implied_do_spec`` has ``tokens``, ``objects``
and optional ``integer_spec`` spans, a ``variable`` token and the
enclosing loop's variable token in ``parent`` (zero at top level).
The ``implied_index`` on each contained region identifies its innermost
loop by that same variable token. Nesting is bounded at 64.

DATA indices are local to the implied DO (19.4); I/O implied DOs
(R1218–R1220) use ordinary variables. The former can have an explicit
integer type starting in Fortran 2018 (J3/18-007r1 R840,
``typed-data-index``). The reader does not check DATA initialization
counts, constant-expression restrictions or I/O specifier compatibility.

FORMAT descriptors
------------------

For a FORMAT statement (R1301–R1322), the semantic index offers a
direct inquiry even when expression trees are disabled::

    use flint_semantics, only: format_spec
    type(format_spec) :: f
    integer :: j
    ! Given a built index idx and primary statement number s:
    call idx%format(s,f)
    if (f%complete) then
        do j=1,f%count
            associate(d=>f%items(j))
                print *, d%parent, d%rule, f%text(d%chars%first:d%chars%last)
            end associate
        end do
    end if

Items are stored in opening order. ``parent`` is an item index, zero
for an outer item. ``code`` is now an integer. Import constants such as
``fmt_group``, ``fmt_p`` and ``fmt_e`` from ``flint_semantics`` to test
it. ``format_label(d%code)`` gives the lowercase JSON label, while the
``chars`` span preserves the written spelling. Groups include their repeat
and parentheses. In ``(2(I3,1X),1PE12.4E3)``, the scale and exponential
edits are separate items even when the ordinary lexer returns ``PE12``
as one token. ``repeat``, ``width``, ``digits``, ``exponent``,
``parameter`` (scale or position), ``string`` and ``values`` (DT
integer list) preserve written operands. A zero first index means absent.

All these spans are inclusive, one-based byte positions in ``f%text``,
the concatenated semantic spellings following FORMAT. Token
``f%first_token+j-1`` occupies bytes ``f%starts(j)`` through
``f%starts(j+1)-1``. Map back through the primary view for physical
coverage. An incomplete parse reports a cursor in ``error``; only
consume items when ``complete`` is true. The reader limits nesting to
64 groups and does not validate field sizes against values, interpret
runtime format strings or simulate I/O.

The feature catalog tracks the deleted H descriptor (N1191 B.1.5,
``format-h``), unlimited groups (J3/10-007r1 R1005, ``unlimited-format``),
EX (J3/18-007r1 R1307, ``format-ex``), and AT and leading-zero controls
(J3/24-007 R1307 and R1319, ``format-at`` and ``format-leading-zero``).
H has no current rule number; its rule is zero. Use fixed form for
legacy Hollerith payloads that depend on blanks or punctuation.

Program and procedure headers
-----------------------------

``call idx%header(s,h)`` fills a ``header_spec`` from ``flint_semantics``.
``rule`` identifies the production, or zero for no match. Check
``complete`` before using the fields. ``name``, ``result_name``,
``ancestor`` and ``parent`` are primary token numbers. ``prefix``,
``arguments``, ``generic``, ``binding`` and ``body`` are primary
token spans. For procedures, the argument span includes parentheses.
``result_type`` is the declaration type written in a function prefix,
excluding modifiers such as PURE. ``elemental`` records an explicit
ELEMENTAL modifier. ``result_name`` is zero when RESULT is omitted.
``binding`` covers the whole BIND clause; ``bind_name`` covers only
the expression after ``NAME=``. These fields are also available in
``tag --grammar --json`` when present.
On a PROCEDURE statement it covers the specific procedure list or the
type-bound declarations; ``prefix`` then covers binding attributes.
The reader checks list boundaries and suffix forms. It does not check
all prefix combinations, generic resolution or interface agreement.

``f(x)=x+1`` can define a statement function (R1547) or assign an
array element. The header inquiry screens out visible local array
declarators and checks preceding statements for evidence of execution.
It reports surviving shapes as ``candidate`` with a ``body`` span.
These remain assignments for ordinary expression and access queries.
Imports, implicit typing and separate declarations can require more
context; candidates alone do not trigger language-profile failures.

Names, operators and literals
-----------------------------

``call t%lexical(form)`` describes a ``flint_source`` token. For an
expanded token number use ``call idx%lexical(i,form)`` with the same
context numbering as ``idx%spelling``. Both return a ``lexical_form``
from ``flint_lexical``. For example, given a built semantic index and
the token number of ``1.25E-02_Wp``::

    use flint_lexical, only: lexical_form, real_rule
    ! ... declarations of idx and i ...
    type(lexical_form) :: form
    character(:), allocatable :: word

    call idx%lexical(i,form)
    if (form%rule==real_rule) then
        associate(k=>form%kind_param)
            if (k%token/=0) then
                word=idx%spelling(k%token)
                print *, word(k%first:k%last) ! Wp
            end if
        end associate
    end if

``first`` and ``last`` on the form delimit the scanner tokens consumed.
Start at the first token: a BOZ prefix and quoted digits, or a logical
value and kind suffix, can occupy two entries. Each part has its own
token number (zero for absent) and one-based inclusive byte positions
within that spelling. Use logical spelling even for continued tokens.
``body`` covers the digits or significand, the quoted contents without
delimiters (including doubled quotes), or the whole name or operator.
An empty string has a present body of length zero. ``exponent_letter``
and ``exponent`` preserve ``E`` and ``-02`` separately.

``rule`` is the specific syntax rule number, or zero for an unrecognized
form. Pass ``label=.true.`` to interpret digits as a statement label.
Keywords have name syntax. Lexical analysis alone cannot establish
whether a name denotes a constant or an intrinsic operator is extended.
``constraint`` reports selected violations: C601 (name length), C603
(zero label), C721 (exponent letter with explicit kind) and C7117–C7118
(binary and octal digits). ``extension`` flags leading underscores and
Q exponents. No numeric conversion or processor kind lookup is involved.

``flint tag --tree --json`` includes rule numbers on literal nodes,
plus kind, exponent, radix and constraint fields when present. Leading
signs are unary nodes. Complex literals (R718) have two child expressions;
whether a named part is a suitable constant requires binding. See
``tests/inquiry.f90`` and ``test_literal_grammar`` in the integration tests.

Profiles track ``literal-kind`` and ``boz-literal`` from Fortran 90
and ``long-name`` for 32–63 character names from Fortran 2003
(compare N1191, R405 and R407 and its 31-character limit with
J3/04-007 C301). These checks describe spellings outside FORMAT.
They do not check where each edition permits BOZ literals.

Designators and image selectors
-------------------------------

For ``y(2)[p,team=t]``, the ``coindexed`` node has two children:
the reference ``y(2)`` and the ``image_selector`` spanning the brackets.
The selector has the cosubscript ``p`` and the ``team`` node as children.
In ``obj%y(2)[p]%field`` the coindexed node belongs to the middle
part of the component chain. Use ``tag --access`` to see both sides
of an assignment. Without targets, the expression region inquiry
returns separate cosubscript and specifier values on the left.

Given an expression tree from ``idx%expression`` and the index ``i``
of a ``coindexed_node``, use the child and sibling links directly::

    base = tree%nodes(i)%child
    image = tree%nodes(base)%next
    arg = tree%nodes(image)%child
    do while (arg /= 0)
        if (tree%nodes(arg)%rule() == 928) then
            print *, idx%spelling(tree%nodes(arg)%token)
        end if
        arg = tree%nodes(arg)%next
    end do

``flint_semantics`` exports the node constants, including ``image_node``
and ``stat_node``, ``team_node``, ``team_number_node`` and ``notify_node``.
The children before the first specifier are the cosubscript expressions.
``%rule()`` returns zero when the node kind alone has no rule mapping.
For instance, a triplet can be a substring range or a section subscript.
Literal details come from ``idx%lexical``.

The reader rejects empty selectors, misplaced or repeated specifiers,
and simultaneous TEAM and TEAM_NUMBER. STAT and NOTIFY operands are
reported as writes. They do not replace the assignment destination.
Coindexed accesses stop local previous-write tracking. Flint does not
check the declared corank, team membership, synchronization, or all
context restrictions such as the placement of NOTIFY (C933).

Language profiles distinguish ``image-selector`` (Fortran 2008,
J3/10-007r1 R624), ``image-stat``, ``image-team`` and
``image-team-number`` (2018, J3/18-007r1 R926), and ``image-notify``
(2023, J3/24-007 R928). ``multiple-subscript`` covers both ``a(@ix)``
and ``a(@lo:hi:step)`` (2023, R920 and R923). The latter retains the
lower, upper and stride slots, including omissions. Flint leaves the
result rank unknown when it depends on the size of a subscript array.
Feature detection requires parsed expression regions. A declaration
such as ``integer :: x[*]`` does not contain an image selector.

Typed queries distinguish a complex object's ``%re`` and ``%im`` (R915)
from actual components with those names. The result retains the
object's rank and kind. Intrinsic ``%kind`` and character ``%len``
inquiries (R916) yield scalar integers. Inspect the suffix's binding
for ``complex_part_binding`` or ``type_parameter_binding``. These
interpretations depend on resolving the parent type; the syntax-only
feature report does not infer them. User-defined type parameters
still require further binding work.

Coshapes and image control
--------------------------

For ``real, codimension[0:n,lo:*] :: a(10), b``, both objects have
corank two. Only ``a`` has an array shape. With a built semantic index,
ask for either declarator by statement number ``s`` and entity number
``k`` (one-based). This works with trees disabled::

    use flint_semantics, only: span, coshape_spec
    ! ... declarations of idx, s, k and t ...
    type(span) :: shape
    type(coshape_spec) :: co

    call idx%declarator(s,k,t,shape,coshape=co)
    if (co%complete) print *, co%corank, co%deferred

``co%tokens`` includes the brackets. A zero first token means no
coshape on this declaration. For a complete coshape, ``bounds(:)``
provides ``lower`` and ``upper`` expression spans and ``colon`` and
``star`` token numbers. Omitted operands remain absent, including
the implied lower cobound of one. ``[:,:]`` has two deferred cobounds.
As with ``shape``, request ``primary=.true.`` for primary token numbers
when includes supply part of the binding context.

``idx%regions`` returns the written specifications in
``coshapes(:ncoshapes)`` in statement order. This includes standalone
CODIMENSION, CHANGE TEAM associations and ALLOCATE. A shared attribute
appears once. A separate CODIMENSION statement is not merged into an
earlier type declaration. A mixed deferred and explicit list or a
missing final star in an explicit coshape yields incomplete coverage.
Expression validity is checked separately. Both ``coarray-spec`` and
``allocate-coarray`` date to Fortran 2008 (J3/10-007r1 R509 and R636).

The region list also retains the ``all_images`` star of SYNC IMAGES
and the ``image_control`` token of directly recognized controls. These
include SYNC, CRITICAL, CHANGE TEAM, FORM TEAM, EVENT, LOCK, UNLOCK,
STOP and allocations with explicit cobounds. A logical IF can guard
such a control. This is a syntactic subset of J3/24-007 11.7.1:
determining all segment boundaries requires execution context, including
implicit deallocations, MOVE_ALLOC, procedure calls and program exit.
FAIL IMAGE and NOTIFY WAIT are outside the list in that draft.

``image_token(tree,id)`` from ``flint_semantics`` takes a name node
index and returns the opening bracket of the image selector that
applies to it, or zero. In ``x[p]%field(i)`` the selector applies to
``x`` and ``field``. Neither ``p`` nor ``i`` inherits it. The same
field on an access occurrence uses the tree's context numbering.
This records explicit coindexing; the selected image can be the
executing image. Flint does not infer inter-image execution order.

Concurrent headers
------------------

``call idx%concurrent(s,h)`` accepts a ``semantic_index`` and returns
a ``concurrent_header`` from ``flint_semantics``. It works with a
declaration-only index. All indices refer to the primary semantic token
stream, including when project includes supply a composed binding context.

For example::

    outer: do concurrent(integer(kind=4) :: i=1:size(a,1):2, j=1:m, valid(i,j)) &
           shared(a) reduce(+:total)
      total = total + a(i,j)
    end do outer

``h%tokens`` includes the outer parentheses. A zero first token means
there is no recognized header. Check ``h%complete`` before using the
remaining fields. ``integer_spec`` includes the type and selector,
``kind_expr`` covers just ``4``, and ``mask`` covers ``valid(i,j)``.
``controls(:)`` gives each index name token and its lower, upper and
optional step spans. ``locality(:)`` retains the keyword token, optional
reduction operation token, and the comma-separated name span for each
clause. Absent tokens are zero. A complete header describes its structure;
it does not establish that a reduction function is permitted or an
expression has the right type.

FORALL uses the same header grammar without locality. The index name
introduces a statement entity for single-line FORALL and a construct
entity for block FORALL and DO CONCURRENT (19.4). The type and access
queries report ``index_token`` for references, including in masks.
Locality names are available syntactically; Flint does not model
per-iteration storage or the effects of reductions.

Language profiles
-----------------

Use a profile to ask whether a project permits each detected feature::

    flint tag --list-features --std=f2008
    flint tag --features --std=f2018 loops.f90
    flint tag --std=f2018 --enable-feature=reduce-locality loops.f90
    flint tag --std=f2023 --disable-feature=forall --json loops.f90

``--list-features`` prints the catalog without reading files.
``--features`` lists occurrences, including permitted ones. Without
either flag, a profile or feature override lists only disallowed uses.
The edition defaults to ``f2023``. Other choices are ``f66``, ``f77``,
``f90``, ``f95``, ``f2003``, ``f2008`` and ``f2018``. A policy can
enable a later feature or disable an older one. Overrides are independent
of option order relative to the edition; the last override for the same
name wins.

``status`` describes the edition: ``not-introduced``, ``standard``,
``obsolescent``, ``deleted`` or ``extension``. ``allowed`` includes project overrides.
Obsolescent features remain standard and are permitted by default.
For the example above, Fortran 2018 permits DO CONCURRENT and SHARED
but disallows REDUCE. Enabling ``reduce-locality`` leaves its introduction
date and historical status unchanged.

``consecutive-operators`` marks a unary sign immediately following an
arithmetic operator, as in ``a - -1.0`` or ``a**-b``. The reported span
identifies the sign. This extension has no introduction year (zero in
the native catalog, omitted in JSON). Every edition disables it by
default. ``flint tag --std=f2023 --strict file.f90`` reports it and
returns status 1; ``--enable-feature=consecutive-operators`` permits it
without changing the tree or its extension status.

When a sign follows multiplication, division or exponentiation, Flint
uses GNU Fortran grouping. For example, ``6./-2.*3.`` groups as
``(6./(-2.))*3.``; Intel ifx 2026.3 groups it as ``6./(-(2.*3.))``.
Parenthesize signed operands for portable meaning. Ordinary leading
signs still apply to the entire multiplicative term.

In native clients, import ``language_profile``, ``catalog``,
``feature_list`` and ``collect_features`` from ``flint_standards``.
For a built index ``idx`` and a statement number ``s``::

    call profile%select_standard('f2018',ok)
    if (.not.ok) error stop 'unknown edition'
    call profile%set_feature('reduce-locality',.true.,ok)
    if (.not.ok) error stop 'unknown feature'
    call collect_features(idx,s,uses)
    do k=1,uses%count
        id=uses%items(k)%id
        print *, catalog(id)%name, profile%status(id), profile%permits(id)
    end do

The ID indexes the current catalog. Persist feature names, not IDs.
``uses%items(k)%token`` points to the identifying token in the primary
semantic view. The source form is reported once, at the first statement.
Empty files have no feature records. A reported span identifies the
evidence, for example the ``reduce`` keyword, rather than the whole loop.

Feature reports leave parsing unchanged. Successful analysis exits 0
by default. Add ``--strict`` to exit 1 on any disallowed use. Invalid
options and analysis failures exit 2. Reports cover only the named features
in the catalog. Absence of findings cannot establish conformance.
For example, the ``module`` entry records module openings, not every
form of USE association. Conditional expressions require a successful
expression parse. TYPEOF and CLASSOF record their data references;
inferring the declared type from these references remains open.
The separate ``--standard`` and ``--no-standard`` scanner options still
control acceptance of Q exponents. Use ``--cpp`` for active branches.

Historical sources
------------------

Years refer to informal language editions (J3/24-007, Table 4.3),
with 1966 as the earliest tracked standard. Features may predate
standardization. A deletion date is the first edition without the
feature, even when an annex names the last edition that included it.

* `WG5 N1191 <https://wg5-fortran.org/N1151-N1200/N1191.pdf>`_,
  introduction and Annex B: FORALL in 1995, deletions including
  PAUSE and ASSIGN, and the obsolescent feature list.
* `J3/04-007 <https://j3-fortran.org/doc/year/04/04-007.pdf>`_,
  introduction, R754 and Annex B: Fortran 2003 constructs, untyped
  FORALL controls and the pre-2008 obsolescent list.
* `J3/10-007r1 <https://j3-fortran.org/doc/year/10/10-007r1.pdf>`_,
  introduction and R752: DO CONCURRENT, typed FORALL, coarray
  synchronization and the change in status of ENTRY.
* `J3/18-007r1 <https://j3-fortran.org/doc/year/18/18-007r1.pdf>`_,
  introduction and R1125–R1130: concurrent locality before REDUCE.
* J3/24-007, introduction, 4.3–4.4, Annex B and C.1: 2023 additions,
  changes in 2018, deletion of arithmetic IF and nonblock DO, and
  obsolescence of FORALL, labeled DO, COMMON, EQUIVALENCE and BLOCK DATA.
  A labeled loop with its own CONTINUE or END DO is distinct from loops
  sharing a terminal statement or terminating on another action.
