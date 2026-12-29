Fortran frontend library
========================

Run ``make frontend`` to build ``build/libflint_frontend.a`` and the
Fortran modules. Start with ``flint_source`` for original text, logical
tokens and outlines. Use ``flint_analysis`` with ``flint_semantics`` for
expanded tokens, declarations and expressions. The ``flint_*`` modules
are the experimental public interface. The optional Python scanner uses
the separate ``libflint_scan.so``.

Loading a file or a string
--------------------------

Both ``source_file`` and ``analysis_file`` accept ``load(path,ok)`` and
``load_string(path,bytes,ok)``. The path determines source form and the
starting directory for includes. The optional ``config`` argument follows
``ok``. Check ``ok`` before using the result. For example::

    program inspect
        use flint_analysis, only: analysis_file
        use flint_semantics, only: semantic_index
        implicit none
        type(analysis_file), target :: file
        type(semantic_index), target :: idx
        logical :: ok

        call file%load_string('memory.f90', 'program p; print *, 1; end', ok)
        if (.not. ok) error stop 'Analysis failed'
        call idx%build(file)
        print *, idx%statement_count(), idx%token_count()
        print *, idx%spelling(idx%token_count())
    end program inspect

Save this as ``inspect.f90`` and compile with the compiler used to build
the archive. With GNU Fortran::

    gfortran -fopenmp -Ibuild inspect.f90 build/libflint_frontend.a -o inspect
    ./inspect

The example has three statements and ends with the token ``end``.
Statement numbers refer to the primary file. ``idx%token_count()`` bounds
token inquiries in the active semantic view, which can include expanded
macros and project-owned includes. ``idx%count()`` remains an alias for
``idx%statement_count()``. A source file's ``token_count()`` counts its
own logical tokens. Token numbers cannot be shared between views.

``load_string`` copies a scalar string. If you already own an allocatable
array of single characters, ``call file%load(path,ok,snapshot=bytes)``
on an ``analysis_file`` moves the allocation into the file. An unallocated
snapshot returns false. ``call file%take_snapshot(bytes)`` moves it back.
Rebuild borrowed views after reloading or moving the source.

Native inquiries
----------------

Build a small dependency reporter with::

    make build/dependencies
    build/dependencies tests/fixtures/geometry.F90

It prints one row per named input, using statement numbers::

    6: area <- value:width
    6: area <- value:height

The example enables preprocessing with no initial definitions. It uses
the same statement and access inquiries as ``tag --dependencies``.
The following interfaces are available from the archive:

* **Source statistics.** With ``use flint_source, only: source_file, metrics``,
  call ``file%statistics(stats,extended=.true.)`` on a loaded file.
  ``stats`` is a ``type(metrics)`` containing counts such as ``statements``,
  ``modules`` and ``arguments``. The ``index`` command calls
  ``index_file(path,stats,ok,config,extended)`` from the same module to
  avoid building a line lookup table for each file.
* **Documentation.** ``flint_analysis`` provides ``analysis_file``,
  ``options``, ``document`` and ``doc_issue``. Call
  ``file%load(path,ok,config)`` and, on success, ``file%documentation(doc,ok)``.
  ``read_document(path,doc,ok,config)`` combines these steps.
  ``doc%notes(i)`` accompanies ``doc%units(i)``; index zero represents
  the external group. ``doc%missing(path,strict,arguments,issues,n)``
  returns the first ``n`` entries of an allocatable ``doc_issue`` array
  in source order. The document owns its data after the file is released.
* **Statements and expressions.** Declare both the ``analysis_file`` and
  the ``flint_semantics`` ``semantic_index`` with ``target``. After
  ``call idx%build(file)``, iterate ``s=1,idx%statement_count()`` and inspect
  ``idx%items(s)%kind`` using the integer constants in ``flint_statements``.
  ``call idx%regions(s,list,access=.true.)``
  includes assignment targets. Use ``idx%expression`` on individual
  regions or ``idx%dependencies(s,list,uses,cursor)`` on the whole list.
  The `analysis stages <grammar.rst#analysis-stages>`_ can also be
  called separately on a reusable tree.
  Use a fresh ``dependency_cursor`` for each forward pass over a file;
  omit it for isolated statements without previous-write tracking.
  ``idx%spelling(token)`` reads tokens in the semantic context, including
  expanded macros. These token numbers are local to that context.
* **Formatting.** ``call file%spacing_edits(style,changes,ok,blocked)``
  accepts a ``policy`` from ``flint_analysis`` and an ``edit_batch`` from
  ``source_edits``. It leaves the source untouched and emits no diagnostics.
  On success, ``changes%items(:changes%count)`` holds the proposed edits
  when the count is positive. ``blocked`` reports edits dropped to avoid
  length violations. Fixed form returns ``ok=.false.``. The CLI uses
  ``prepare_format`` and ``check_format`` to report diagnostics in file
  order before applying its separate diff and write policies.
* **Navigation.** ``flint_project`` exposes ``project_index`` and
  ``project_visitor``. Declare the index with ``target`` and call
  ``project%build(paths,ok,config)`` with a ``type(string)`` array.
  ``config`` is optional. The earlier ``paths,config,ok`` order also works.
  Pass an optional ``include_policy`` implementation to identify
  project-owned includes. By default only primary files are owned.
  Reuse the linked index with
  ``project%visit(command,name,depth,visitor,status)`` for ``calls``,
  ``callers``, ``uses`` and ``extends``. The first argument also accepts
  ``query_calls``, ``query_callers``, ``query_uses`` and ``query_extends``
  from ``flint_project``. ``query_label`` maps codes to command names.
  To handle integer roles, extend ``project_event_visitor`` and implement
  ``receive`` with the same arguments as ``accept`` except for an integer
  ``role``. Compare it with constants such as ``event_definition`` or
  ``event_call`` and use ``event_label(role)`` for display.
  The original ``project_visitor`` continues to receive names,
  roles, parents, paths, line numbers, depths and last-child flags.
  ``visit_ok`` (0) means success and ``visit_missing`` (1) means no match.
  ``visit_error`` (2) covers ambiguity, an invalid command or a query
  before a successful build.
* **Macro inventory.** ``flint_macros`` provides ``macro_index`` and
  ``macro_visitor``. ``call inventory%build(paths,ok,visitor)`` visits
  directives mentioning macro names in all branches. Omit the visitor
  to collect just ``inventory%keys``, ``totals`` and ``includes``.
  Use ``keys%n`` as the populated length of the name and count arrays.

Ownership and reuse
-------------------

The semantic index borrows the
file and any supplied project lookup. Keep their targets alive and unchanged
while querying. Rebuild indexes in place; intrinsic assignment of objects
containing internal pointers does not rebase those pointers. For a linked
type lookup or formatting pass, ``flint_analysis`` also provides
``analysis_set``. The CLI captures one summary per file, links the set
once and reconstructs each report target from its retained snapshot.
Dependency sources supply summaries only and need no retained source bytes.
Call ``reserve(n)`` before capture. After a successful link, another
capture or link returns ``ok=.false.`` and preserves the existing set.
Finish using its readers before calling ``reserve`` to start a new set.
``select_file`` requires a typed link and a matching semantic view.

For a typed link, mark external sources when capturing them::

    call project%reserve(2)
    call project%capture(1, client, ok, types=.true., operands=.false.)
    if (.not.ok) error stop 'client'
    call project%capture(2, library, ok, types=.true., operands=.false., &
                         dependency_path='lib/fields.f90')
    if (.not.ok) error stop 'library'
    call project%link(.true., ok)
    if (.not.ok) error stop 'link'
    call project%select_file(1, client, ok)
    if (.not.ok) error stop 'view'
    call idx%build(client, lookup=project%imports)

The path is a copied label on the summary. It does not participate in
Fortran lookup or grant permission to edit a file. The native caller
chooses which files to report or change. A linked ``idx%bind`` can
distinguish imported arrays and specific functions before inference,
even with ``types=.false.`` on the index. Generic selection still needs
the actual argument facts.

Lexical name resolution
-----------------------

Use ``flint_semantics`` to ask about a spelling in a statement's
scope before inference. For example, with a built index for
``tests/imports/client.f90``::

    type(name_resolution) :: info
    info = idx%resolve_name(4, 'temp')
    print *, trim(resolution_label(info%status))
    if (info%status == name_unavailable) print *, info%module_name, info%remote_name

With the client alone this identifies ``fields`` and ``temperature``.
With ``fields.f90`` supplied as a dependency, the result is
``name_dependency`` with ``file`` and ``dependency_path``. The inquiry
also works on a binding-only index. Keep the index and file as ``target``
objects. Without an existing link the first inquiry builds a private
one-file link, reused until the index is rebuilt. This leaves the
identities returned by other standalone inquiries unchanged.

``status`` describes the evidence for the lexical name:

* ``name_local``: declaration or host association within the file.
* ``name_project``: USE association within the project or a declaration
  in another project file. ``file`` is the one-based summary number.
* ``name_dependency``: the defining file has a dependency label.
* ``name_intrinsic``: an explicit intrinsic declaration or a recognized
  intrinsic module entity.
* ``name_unavailable``: an explicit USE item names a declaration
  unavailable to the link. ``module_name`` and ``remote_name`` are
  case-folded, following renames through available re-exports.
* ``name_unverified``: a supplied module does not establish a visible
  export for an explicit import.
* ``name_ambiguous``: competing bindings or duplicate module providers.
* ``name_unknown``: no lexical answer.

Check ``incomplete`` separately. A missing wildcard provider can leave
other candidates open, even with a known declaration. A missing scope
or mismatched snapshot also makes lookup incomplete. An explicit import
records what the source requests; the provider may never export that name.
Use occurrence bindings for components, construct associates, implied DO
indices and the selected specific of a generic. Lexical lookup alone
does not establish a call target, procedure interface or return type.

Run ``make check-native`` for all native tests. To check a single area,
build and run its program, for example ``make build/test_lifecycle``
followed by ``build/test_lifecycle``. The corresponding file in ``tests/``
shows the calling sequence:

* ``lifecycle.f90`` checks snapshots, view lifetimes and linked summaries.
* ``analysis.f90`` exercises the public inquiries and visitors.
* ``frontend.f90`` checks indexing, expansion and source refresh.
* ``declarations.f90``, ``expressions.f90`` and ``project.f90`` exercise
  statement readers, expression analysis and linking independently.

Tokens, gaps and comments
-------------------------

The experimental ``flint_source`` module provides direct inquiries over
one file. ``flint lexemes`` uses its physical fragment interface. Build
and run a standalone consumer with::

    make build/docstrings
    build/docstrings examples/docstrings.f90
    build/docstrings --outline examples/docstrings.f90

The example implements its own ``docstring(gap)`` function for adjacent
``!>`` and ``!!`` lines. By default it reports the following token;
``--outline`` limits it to explicit outline entries and prints their
kinds and names. A minimal inquiry looks like this::

    use flint_source, only: source_file, token, liminal
    implicit none
    type(source_file), target :: file
    type(token) :: word
    type(liminal) :: gap
    logical :: ok
    integer :: i

    call file%load('tests/fixed/loops.f',ok)
    if (.not.ok) error stop 'Cannot read source'
    do i=1,file%token_count()
        word=file%token(i)
        gap=word%before()
        print *, word%line(), word%column(), word%spelling(), gap%count()
    end do

The default is raw source. Configured
preprocessing selects active tokens without expanding macro bodies.
Check ``ok`` before inquiries. Declare the owner ``target``; handles
borrow it and expire on assignment, reload or destruction. Token and
fragment indices start at one. Out-of-range indices are programming
errors. ``offsets()`` returns the zero-based half-open byte range;
``line()`` and ``column()`` are one-based, counting columns in bytes.

``word%text()`` returns the original bytes covered by a logical token;
``word%spelling()`` returns its reconstructed spelling. ``file%gap(i)``
is the gap after token ``i`` and before token ``i+1``. Gap zero precedes
the first token, and covers the entire file if there are no tokens.
Iterate a gap with ``gap%count()`` and ``gap%fragment(j)``. To include
fragments *inside* continued tokens, use ``file%fragment_count()`` and
``file%fragment(j)`` or ``call file%visit_comments(visit)``. The callback
takes one ``type(source_fragment), intent(in)`` argument. It receives
every physical fragment classified as a comment, in source order; use
``inactive()`` to check CPP selection. Opaque disabled lines remain opaque.

For a single token, ``word%is_name()`` tests for an identifier (including
keyword spellings) and ``word%matches('total')`` ignores case. To search
the whole file, use the same iterator as ``flint find``::

    use flint_source, only: source_file, name_search, name_match, token
    implicit none
    type(source_file), target :: file
    type(name_search) :: search
    type(name_match) :: hit
    type(token) :: field
    logical :: ok

    call search%compile('grid%area',ok)
    if (.not.ok) error stop 'Invalid query'
    call file%load_string('demo.f90','x = Grid % AREA + grid%area',ok)
    if (.not.ok) error stop 'Cannot read source'
    call search%start(file)
    do while (search%next(hit))
        field=hit%component(2)
        print '(i0,4a)', field%column(), ': ', field%spelling(), ' in ', hit%text()
    end do

Compile an identifier or a ``%``-separated chain once. Call ``start``
for each loaded file or to rewind. ``next`` yields overlapping matches
in source order within individual statements. It overwrites its output
argument; a saved copy remains valid while the file is unchanged.
``hit%component_count()`` counts names, excluding separators. For the
first hit above, ``hit%spelling()`` is ``Grid%AREA`` and ``hit%text()``
is ``Grid % AREA``. Matching is lexical and does not require resolved
declarations. ``file%line_text(i)`` returns the original bytes of line
``i`` without its line ending, for ``1`` through ``file%line_count()``.

Native outline inquiries
------------------------

``flint outline`` uses the experimental ``flint_source`` interface.
The same entries can be read in source order without parsing CLI output::

    use flint_source, only: source_file, source_outline, outline_entry
    implicit none
    type(source_file), target :: file
    type(source_outline) :: tree
    type(outline_entry) :: node
    integer :: i
    logical :: ok

    call file%load('tests/fixtures/geometry.F90',ok)
    if (.not.ok) error stop 'Cannot read source'
    call file%outline(tree)
    do i=1,tree%count()
        node=tree%entry(i)
        print '(i0,4a)',node%line(),': ',trim(node%kind()),' ',node%name()
    end do

``parent()`` gives the enclosing entry's one-based index in this outline,
or zero at file scope. ``is_last_child()`` is true when no later entry
has the same parent. Anonymous blocks are skipped. ``opening_statement()``
and ``closing_statement()`` are one-based file statement numbers; zero
means no matching close was found. ``is_implicit()`` identifies a
headerless program. Its opening is the first statement of the program,
its header span is empty and it has no name. ``is_abstract()`` distinguishes
an abstract interface from an unnamed ordinary interface.

``name()`` preserves case and joins generic names such as ``operator(+)``.
``text()`` preserves the physical bytes from the first code token through
the name, including any procedure prefix. For just the program units,
``call file%outline(tree,units_only=.true.)`` skips statement classification
and starts each explicit heading at the unit keyword, as in ``--flat``.
Parent indices refer to the selected view. Entries borrow the file and
remain usable when the outline is rebuilt, until the file is reloaded
or released.

``first_token()`` returns the first token of the opening statement in
either view. Its preceding liminal can contain documentation. Try the
standalone example on its own source::

    make build/docstrings
    build/docstrings --outline examples/docstrings.f90

Example: MOM6 index case
------------------------

``examples/index_case.f90`` is a standalone consumer of the native API.
Build it and run it on a MOM6 checkout with dynamic symmetric memory::

    make build/index_case
    mom=samples/mom6
    build/index_case -I "$mom/src/framework" \
        -I "$mom/config_src/memory/dynamic_symmetric" \
        "$mom/src/core/MOM_dynamics_unsplit.F90"

Pass all related files in one invocation to resolve USE renames and
derived-type components across files. For example, in Bash::

    mapfile -d '' sources < <(find "$mom/src" -type f -iname '*.f90' \
        ! -path '*/CVmix/*' -print0 | sort -z)
    build/index_case -I "$mom/src/framework" \
        -I "$mom/config_src/memory/dynamic_symmetric" "${sources[@]}"

The checker infers case separately for each dimension from symbolic
bounds after preprocessing. For instance, ``G%IsdB:G%IedB`` suggests ``I``,
``G%jsd:G%jed`` suggests ``j``, ``GV%ke`` suggests ``k``, and ``0:GV%ke``
or ``nk+1`` suggests ``K``. It also checks vertical profiles and slices.
The same loop can legitimately contain ``u(I,j,k)`` and ``h(i,j,k)``.
Only the spelling of the subscript at each reference matters. A simple
literal offset such as ``K-1`` preserves the expectation.

Diagnostics include the subscript's physical line and byte column and
the declaration's location. Treat them as review candidates: for example,
an extra storage element can look like an interface dimension. Unresolved
arrays, unknown dimensions, sections, more complex subscript expressions
and index spellings supplied by macro replacements are skipped. The tool
never edits files. Exit status is 0 for no findings, 1 for findings and
2 for a usage or analysis error. Counts go to standard error.

The checker defaults to at most six OpenMP workers and prints findings
in input order. Set ``OMP_NUM_THREADS`` to override the default, up to
the number of files and available processors. Each worker
copies the linked ``project%imports`` into a private ``project_lookup``
and selects a snapshot with ``call file%select_view(reader,i,ok)``.
The project owns the shared declarations and must outlive all readers.

By default the checker reloads candidate files after linking and checks
their snapshots. Pass ``--retain`` to keep their expanded tokens, source
bytes and classified statements in memory instead. This saves a second
preprocessing pass, but memory consumption grows with the total size of
the candidate files. Both modes collect declarations from all files.

For retained files, ``call file%release_tokens()`` drops the physical
and logical token tables before declaration capture. It invalidates
borrowed logical tokens; reload the file before requesting those tokens,
documentation or formatting. Keep both the file and its declaration
index alive as ``target`` objects. After linking and selecting the
file, ``call idx%resolve_declarations(reader)`` prepares the same index
for expression queries without classifying the statements again.

``idx%capture_declarations`` reuses the statement classification from
project summary collection for an uncomposed primary file. In the second
pass, ``idx%may_subscript(s,'ijk')`` cheaply checks for a single-letter
name following an opening parenthesis or comma, ignoring case. It also
accepts an optional expression region. Calls can match this filter, so
the checker still parses and binds each candidate. Passing
``resolve_data=.true.`` to ``idx%expression`` requests declaration
identities without classifying accesses. ``call idx%read_token(t,word)``
copies a spelling into a caller-owned deferred-length allocatable string.

The example collects declarations before checking references, so input
order is immaterial. On a ``semantic_index``, ``entity_count(s)`` counts
the declarators of statement ``s``. ``call idx%declarator(s,k,t,shape)``
returns the name token and the inclusive token span of its shape, including
parentheses. A zero first token means no known shape. For a data reference,
``call idx%declaration(binding,file,t)`` identifies the local declaration
(``file=0``) or the defining file's one-based project index and semantic
token. A zero ``t`` means unknown. Use token numbers only with their
own view. ``call idx%location(t,line,column,exact)`` returns zero locations
for tokens outside the primary source. ``exact`` tests whether the physical
bytes spell the token verbatim; it does not establish edit safety.

Use the inferred ``type_fact%rank`` for the number of dimensions.
For example, ``integer, parameter :: n(2)=[2,3]`` followed by
``integer a(n)`` gives one written bound and rank two. An unknown
extent can coexist with a known rank. ``lower_vector`` and
``upper_vector`` are local token spans used for lazy extent checks.
They can refer to the initializer of a named constant or a bound
shared by all dimensions. For the original syntax use ``declared_shape``.
The binding's
``use_associated`` flag distinguishes a resolved USE path from host
access when checking definitions of protected objects.

Attribute evidence
~~~~~~~~~~~~~~~~~~

On a typed index, ``a = idx%attributes(s,k)`` returns ``attribute_info``
for declarator ``k`` in primary statement ``s``. For example::

    use flint_semantics, only: attribute_info, attr_save
    type(attribute_info) :: a

    a = idx%attributes(2,1)
    if (a%violates(815)) print *, 'Repeated attribute'
    if (a%saved) print *, 'SAVE evidence', a%first(attr_save)

``name`` is the declaration token, zero if unavailable. Nonzero tokens
refer to the composed semantic view. ``first`` and ``repeated`` give
the first two explicit sites by attribute kind: an inline keyword, a
name in a separate list, or an opening delimiter for an entity shape.
A declarator shape overrides a shared shape. ``dummy``, ``result_name``,
``initializer`` (the operator), ``data_object`` and ``common_object``
record additional contributions. ``save_all`` is a blanket SAVE token;
``scope_save`` records implicit SAVE from the enclosing unit.

For ``integer :: x=1,y`` in a subroutine, only ``x`` has initialization
evidence. A following ``save x`` confirms its implied SAVE. It takes a
second explicit specification to trigger C815.

Check ``automatic_known`` before interpreting ``automatic``. In a
subroutine with integer dummy ``n``, ``real :: a(n:n), b(1)`` declares
two arrays of extent one. Only ``a`` is automatic because its bounds
depend on ``n``. With a blanket ``save``, the inquiry reports
``saved`` for ``b`` and leaves ``a`` eligible for cleanup.
An explicit ``save a`` instead triggers C814 and C862. Initialization
alone can trigger C814 through implied SAVE.

``saved`` records positive evidence for persistence. When automatic
status is unresolved, the inquiry retains the written SAVE sites,
withholds ``saved`` and marks the result incomplete. END BLOCK then
retains possible cleanup and reports ``gap_implicit``.

``common_object`` identifies an occurrence in a COMMON list.
``common_name`` gives a named block's name token and ``blank_common``
identifies blank common. These last two include indirect membership
through EQUIVALENCE. ``common_save`` and ``common_bind`` point to
the block name in a SAVE or BIND statement. ``equivalence_save``
points to a *different declarator* contributing SAVE through an
equivalence set. These sources leave ``first(attr_save)`` available
for an explicit specification on the object itself.

``incomplete`` flags detected gaps while reading the scope. A false ``violates(c)``
means no violation detected by the implemented checks. This on-demand
inquiry scans the declaring scope; END BLOCK shares one scan for its locals.

Storage sequences
~~~~~~~~~~~~~~~~~

On a typed index, ``q = idx%storage(s,k)`` returns ``storage_info``
for an explicitly declared member of COMMON or EQUIVALENCE. Import
``storage_info``, ``numeric_storage`` and ``character_storage`` from
``flint_semantics``. For example, with ``integer a(3),b`` in statement
2 and ``equivalence(a(2),b)``, ``idx%storage(2,2)`` reports ``offset=1``,
``units=1``, ``total=3`` and ``unit=numeric_storage``.

``offset`` is zero-based from the first unit of the common block or
the earliest unit of an independent equivalence group. ``units`` counts
the member's storage units and ``total`` counts the sequence, including
trailing extensions. A negative count or offset is unknown. Positions
count units in sequence order, even in mixed blocks. They cannot be
used as byte offsets. ``unit`` identifies the member's unit category;
zero means unavailable. ``common``, ``blank_common`` and ``saved``
describe local evidence.

With a selected typed project, ``peers`` counts other supplied scopes
compared for this common block. ``size_conflict``, ``unit_conflict``,
``save_conflict``, ``target_conflict`` and ``bind_conflict`` identify
disagreements with those peers. ``layout_conflict`` concerns local
positions, for example an extension before the beginning of a block.
``incomplete`` marks missing evidence, including unsupported storage
classes. An unlinked inquiry measures the local sequence only.
Zero peers or clear conflict flags cannot establish program validity.

Array characteristics
~~~~~~~~~~~~~~~~~~~~~

``use flint_semantics, only: array_info, unknown_bound`` makes the
result type and unknown integer marker available. On a typed index,
``a = idx%array(s,k)`` queries declarator ``k`` of type declaration
``s``. It consults separate attributes and the selected project link.
The structural ``idx%shape`` and ``idx%declarator`` inquiries retain
the written form. For example, given statement 2 below::

    integer, parameter :: n=3
    real :: a(0:n-1,2*n)

the following inquiry reports rank 2, corank 0, extents 3 and 6::

    type(array_info) :: a
    a = idx%array(2,1)
    print *, a%rank, a%corank
    if (a%rank>0 .and. a%rank<=size(a%extent)) print *, a%extent(:a%rank)

``rank`` and ``corank`` are negative when unknown. Each axis has
independent ``lower`` and ``extent`` entries: an unknown lower bound
uses ``unknown_bound``, an unknown extent uses −1 and an empty range
has extent zero. ``constraint`` is the number of a detected violation
such as 822 for excessive combined rank. Zero means no implemented
check exposed a contradiction. Invalid ranks can exceed the storage
limit; check the rank before slicing. For a supported integer named
constant, ``count`` is zero for a scalar or the vector length for an
array. ``value(1)`` or ``value(:count)`` holds the bounded inquiry's
result. Negative count or ``unknown_bound`` indicates missing evidence.

``type_fact%extent`` carries per-axis results through expressions.
``shape_conflict`` records a proven mismatch between operands and
``invalid_section`` records a known section violation. They contribute
to ``assignment_shape``. A repeated destination vector index instead
contributes to ``assignment_destination``. These fields do not check
all bounds or establish that all runtime subscripts are valid.

For scalar integers, ``type_fact%integer_value`` supplies a known
value or ``unknown_bound``. This includes selected arithmetic and
intrinsic results, such as ``size(a(i:i+6:2))`` when ``i`` is a
stable local integer. The section has four elements wherever the
reference is valid. Its absolute position can remain unknown.
A known value alone does not establish that the expression satisfies
the constant expression requirements of 10.1.12.

For integer vectors, ``idx%array`` can retain up to 15 elements.
For example, ``integer, parameter :: v(0:2)=[2,4,6], w(*)=v(2:0:-1)+1``
gives ``w`` the values ``[7,5,3]``. The evaluator supports nested
implied DOs, selected elemental intrinsics and one-argument SUM,
PRODUCT, MINVAL and MAXVAL. Constructor size can be known independently
of element values. RESHAPE can use a named constant SHAPE vector for
both result extents and the source capacity check.

For selected pure functions Flint reads a single result assignment
over integer literals and required scalar default integer arguments.
It evaluates the arithmetic without executing user code. Ordinary
calls can use keyword association. In automatic array bounds the
supported calls use positional arguments and a module function
visible locally or through supplied source. An internal function
cannot be a specification function (10.1.11 paragraph 4).

For stable local ``k``, ``a(1:10:k)`` and ``b(2:11:k)`` have equal
lengths for every legal stride. Both individual extents can remain
unknown. ``a(i:i:k)`` has one element when valid. These conclusions
do not establish that ``k`` is nonzero at runtime.

The evaluator limits integer magnitudes, work and recursion. It
leaves unsupported expressions, cyclic definitions and out-of-range
results unknown. The original expression tree and source remain
available. Source summaries can retain unresolved integer operations
and names for a later link; those names resolve in the declaring
module. The same summary can participate in different links.

``call idx%provider(binding,file,dependency_path)`` looks up the file
owning a linked object or selected procedure after inference. ``file``
is a one-based summary index, or zero without a linked identity. The
optional last argument is a deferred-length allocatable character variable.
It is allocated only for an external provider. Renames and re-exports
identify the defining file. The label names the compilation source,
which can itself contain included declarations.

Procedure interfaces and argument checks
----------------------------------------

For a function or subroutine definition, pass the primary opening
statement number to ``call idx%unused_arguments(s,tokens,intents)``.
Both outputs are allocatable integer arrays; ``intents`` is optional.
Each positive ``tokens(k)`` identifies an apparently unreferenced dummy
in the composed view. Zero marks a referenced or unassessed slot.
``intents(k)`` gives the interface intent or ``intent_unspecified``.
An unsupported header or interface body returns empty arrays. See the
`semantic reports <cli.rst#semantic-reports>`_ for limitations.

For a function reference use ``bindings(i)`` after inference. For a
subroutine use ``callee = idx%call_binding(s)`` with the primary statement
number, including for a CALL inside a single-line IF. This inquiry leaves
the individual argument regions intact. With access regions enabled,
the callee name's binding carries the same information.

For a resolved function, ``local_function`` or ``project_function``
identifies the invoked procedure. On the call node, ``attributes`` can
also carry positive ``is_pointer`` and ``is_procedure`` evidence about
its result. For example, in ``q=>get()`` these bits can establish that
``get`` returns a procedure pointer. The interface returned by
``idx%signature`` still describes ``get``. Compatibility with ``q``
requires a separate check.

For a resolved user procedure, inspect its explicit interface::

    ! idx is a typed semantic_index declared with TARGET.
    ! Import these types and is_optional from flint_semantics.
    type(reference_binding) :: callee
    type(procedure_interface), pointer :: sig
    integer :: k

    callee = idx%call_binding(s)
    sig => idx%signature(callee)
    if (associated(sig)) then
        if (allocated(sig%dummy)) then
            do k=1,size(sig%dummy)
                print *, trim(sig%names(k)), sig%dummy(k)%declared%rank, &
                    iand(sig%dummy(k)%attributes,is_optional) /= 0
            end do
        end if
    end if

Treat the pointer as read-only. Its lifetime is bounded by the index
and, when linked, the underlying project summaries. A null pointer means
no declared interface is available. An unallocated dummy list means
the header was incomplete or unsupported; a zero-sized list means no
arguments. ``sig%elemental`` describes the procedure. ``sig%pure_procedure``
includes implicit purity of elemental procedures unless explicitly
declared impure. The dummy records
are in declaration order from the header and carry type and rank facts,
attribute flags, ``assumed_shape``, ``value``, ``contiguous`` and
``intent`` (``intent_unspecified``, ``intent_in``, ``intent_out`` or
``intent_inout``). ``elements`` gives the explicit array element count
when known, or −1 otherwise. For ``a(n)``, ``extent_dummy`` identifies
the dummy position of ``n`` if present. Flint can use a literal actual
at that position even when arguments are reordered by keyword.
The function result is still in ``facts(i)``.

Mapping actual arguments to dummies
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

For a CALL, request ``dummy_slots`` while resolving the callee::

    integer, allocatable :: slots(:)
    integer :: j

    callee = idx%call_binding(s, dummy_slots=slots)
    if (allocated(slots)) then
        sig => idx%signature(callee)
        do j=1,size(slots)
            print *, j, trim(sig%names(slots(j))), sig%dummy(slots(j))%intent
        end do
    end if

For ``call put(c=x,a=2)`` with interface ``put(a,b,c)`` and optional
``b``, the result is ``[3,1]``. Each entry is a one-based dummy index
in the selected specific's interface. The array follows source order
and remains usable after the temporary CALL tree is released. An
allocated empty array means a successful association with no actuals.
An unallocated result means no complete mapping was established.

For functions, pass ``dummy_slots=slots`` to ``idx%expression`` or
``idx%infer``. The output parallels the expression tree so nested calls
can share the buffer. For a reference node ``i``, get the selected
specific's interface and visit its direct arguments::

    call idx%expression(s, region, tree, facts, bindings, dummy_slots=slots)
    i = tree%root  ! Here the expression is a function reference.
    sig => idx%signature(bindings(i))
    j = tree%nodes(tree%nodes(i)%child)%next
    do while (j /= 0)
        if (slots(j) /= 0) print *, trim(sig%names(slots(j)))
        j = tree%nodes(j)%next
    end do

Only ``slots(:tree%count)`` belongs to the current tree. A keyword
argument carries its slot on the keyword node. Zero means the node has
no established dummy association. Reuse the allocatable buffer across
expressions. Omitting the argument skips storage for both inquiries.

Both forms describe resolved user procedures with explicit interfaces.
Missing required arguments, repeated or unknown keywords and unresolved
generics leave no map for that call. An independent type, rank or
definability error can leave the mapping intact. Check argument validity
separately. Dummy intent alone cannot establish all effects of a call.

Assignment checks
~~~~~~~~~~~~~~~~~

For an ordinary assignment (R1033), including an embedded assignment,
ask the typed index about the statement as a whole::

    use flint_semantics, only: semantic_index, procedure_interface, &
        assignment_check, assignment_invalid, assignment_unknown, assignment_reason_label
    type(semantic_index), target :: idx
    type(procedure_interface), pointer :: sig
    type(assignment_check) :: check
    integer :: s

    ! After idx%build(file), with s set to the assignment statement:
    check = idx%assignment(s)
    select case (check%status)
    case (assignment_invalid, assignment_unknown)
        print *, trim(assignment_reason_label(check%reason))
    end select
    sig => idx%signature(check%specific)

For repeated inquiries, declare a caller-owned ``type(assignment_workspace)``
from ``flint_semantics`` and call ``idx%assignment(s,work)``. It reuses
region, tree, fact and binding storage across statements. The returned
check is independent of that storage.

``assignment_unchecked`` means the inquiry did not obtain an R1033
operand pair. ``check%pointer`` identifies recognized pointer assignment
(``=>``), which has separate validity rules.
``assignment_invalid`` reports a known contradiction. For example,
``a=0`` with ``integer a(*)`` violates C1015; ``a(1)=0`` does not.
``assignment_unknown`` includes unresolved dispatch and runtime shape
questions. ``assignment_valid`` means the implemented checks passed.
Check the operands and enclosing constructs independently before editing.

The inquiry compares intrinsic categories and ranks, allows scalar
expansion, compares known extents axis by axis and accounts for whole
allocatable array reallocation. It leaves both operands in their original
types. It checks named constants and INTENT(IN) restrictions using the
destination binding. General component definability, type parameters,
coarray restrictions and dynamic dispatch remain incomplete.

``specific`` identifies a uniquely selected subroutine for defined
assignment, including through linked source. It remains available when
a subsequent check fails, for example when WHERE requires an elemental
procedure. An absent specific alone cannot establish intrinsic assignment.
The generic search supports ordinary interfaces and gives matching
nonelemental specifics priority over elemental expansion. Linked analysis
also follows a public type-bound assignment on a nonpolymorphic left
operand to a concrete procedure in the type's host, including a renamed
binding. Inheritance, dynamic dispatch, right-hand passed objects and
merging visible overload sets remain incomplete.

Statement effects
~~~~~~~~~~~~~~~~~

On an index built with trees and types, request one statement at a
time. For example, to find potential definitions of named objects::

    use flint_semantics, only: semantic_index, statement_effects, effect_workspace
    use flint_effects, only: effect_define
    type(semantic_index), target :: idx
    type(statement_effects) :: result
    type(effect_workspace) :: work
    integer :: s, i, j

    ! After idx%build(file):
    do s=1,idx%count()
        call idx%statement_effects(s,result,work)
        do i=1,result%count
            if (result%events(i)%operation/=effect_define) cycle
            j=result%events(i)%subject
            if (j==0) cycle
            print *,s,idx%spelling(result%subjects(j)%token),result%events(i)%possible
        end do
        if (.not.result%complete()) print *,s,'coverage gaps:',result%gaps
    end do

The inquiry works out of order. Reuse one workspace per worker.
The result owns reusable buffers; only ``events(:count)`` and
``subjects(:nsubjects)`` are current. Event order follows analysis
and does not specify execution order. The older ``%effects`` inquiry
still returns syntactic access modes.

* ``subject`` is a one-based index, or zero for an event such as
  synchronization or possible IEEE state changes without a named object.
  ``root`` holds the binding of the base object. ``tokens`` spans the
  designator in the composed semantic view, ``token`` identifies the
  reported name, and ``image`` identifies an image selector if present.
  Implicit subjects can point into declarations. A linked defined
  assignment uses the local ``=`` token and identifies the selected
  procedure through ``root%project_subroutine``.
  ``selected`` distinguishes a selection such as ``a(i)%v`` from a
  bare name. For a subject ``o`` with ``o%first<=o%last``, inspect
  ``result%selections(o%first:o%last)`` for the ordered path of
  components, indices, triplets, vectors, images and pointer steps.
  Each step retains its token span. Literal indices and explicit literal
  triplets also supply ``bounds%lower``, ``bounds%upper`` and signed
  ``bounds%stride``. With nonzero ``origin``, the endpoints are offsets
  from the named integer constant declared at that token. For example,
  ``n:n+6:2`` supplies offsets 0 and 6 and stride 2. Zero stride means
  no fixed range. ``bounds%empty()`` tests for a known empty selection.
  For a scalar subscript relative to an enclosing counted ``DO`` or
  ``DO CONCURRENT`` index, ``loop_opening`` gives the opening statement,
  ``index_token`` the index name in that header and ``offset`` the
  signed literal displacement. These use the composed view. For example,
  ``a(i-1,j)`` has offsets -1 and 0. Two concurrent indices can share an
  opening but have different tokens. A zero ``index_token`` means no
  loop binding was established. Loop indices leave ``bounds%stride``
  zero so a later iteration cannot reuse them as constant bounds.
  ``selector`` marks reads used to
  compute selections.
  ``indirect`` records pointer involvement. The operation distinguishes
  association changes from definitions through the pointer.
* ``guard`` is the nearest controlling statement in the composed view
  (zero if absent). For an event with positive ``depth``,
  ``result%controls(:event%depth)`` gives the outermost to innermost
  conditions. Each entry carries a construct ``opening``, a ``statement``
  and a ``kind``. An ELSE IF body requires ``condition_false`` for
  earlier tests and ``condition_true`` for its own. The test itself
  requires only the earlier failures. WHERE uses ``mask_true`` and
  ``mask_false`` analogously. ``selected_arm`` identifies a SELECT
  guard and ``loop_iteration`` identifies the DO containing a body.
  These are structural conditions; they do not prove reachability.
  Ordinary counted DO headers report initialization and a separate
  implicit read and definition at ``phase_iteration`` for each increment.
  ``concurrent_iteration`` identifies DO CONCURRENT. For an index or
  explicit locality, ``construct`` and ``local_token`` identify the
  header and name. Inspect ``locality`` before interpreting the outer
  declaration: ``locality_index``, ``locality_local``, ``locality_init``
  and ``locality_reduce`` denote iteration entities, while
  ``locality_shared`` retains the outer storage. Zero leaves locality
  unspecified. The header reports initialization, iteration end and
  reduction effects on the corresponding subjects. A bound concurrent
  index uses its header token for identity, even without an outer
  declaration. By default ``gap_control`` remains because iteration
  independence has not been established.

  Consumers that account for unordered iterations can call
  ``idx%statement_effects(s,result,work,concurrent_controls=.true.)``.
  This accepts complete, unlabeled ``DO CONCURRENT`` constructs with
  no locality clauses or only ``SHARED``. It also accepts a single
  ``LOCAL(k)`` when a counted ``DO k`` fills the body. Reaching
  definitions checks for an independent local integer before excluding
  private counter updates from writes to the outer declaration.
  The opening owns the index
  definitions; the closing statement needs no separate increment.
  Other gaps still apply. In particular, an index used in a mask belongs
  to the new iteration, while a name used in a bound refers to the
  enclosing scope. Reaching definitions and the array dependency pass
  request this mode. Shared scalar writes remain barriers.

  ``masked`` marks evaluation under WHERE control. A nonelemental call
  and its arguments, or an array constructor and its elements, are
  evaluated outside the WHERE masks. Their events retain enclosing
  loop and IF conditions. For unresolved evaluation classes check
  ``gap_control`` before relying on the mask. ``possible`` qualifies the operation **under**
  the guard and ``phase``. For example, a present ordinary scalar OUT
  argument loses its definition at ``phase_entry``. A definition at
  ``phase_body`` is possible. ``dummy`` is the selected dummy position
  when established. ``evidence`` identifies direct, implicit, interface
  or intrinsic rules. An interface alone leaves ``gap_body`` set.
* ``gaps`` is a bit mask; use ``iand(result%gaps,gap_io)/=0`` and
  similar checks with constants from ``flint_effects``. ``complete()``
  means no gap was recorded by the current statement rules. These
  experimental rules cannot establish transformation safety. Gaps
  include unsupported statements, missing identities, unmodeled
  aliases, concurrent loop control, hidden calls, I/O outcomes, intrinsic
  procedures and environmental effects. Some statements have no
  events and a nonzero gap mask.
* ``result%storage_gaps(condition)`` gives the mask used for dependency
  searches. Pass true for the test action of a single-line IF. It excludes
  ``gap_environment`` when only IEEE effects account for that bit.
  ``ieee_condition`` and ``ieee_action`` distinguish the test from the
  action. Other environmental effects retain the gap. ``gaps`` and
  ``complete()`` still describe all effects.
* ``condition_gaps`` is the gap mask for the test of a single-line
  ``IF``, or ``-1`` when no separate test was analyzed. It includes
  syntax and enclosing control gaps. For ``if (x<0) return``, missing
  information about cleanup on return affects ``gaps`` but does not
  make the test incomplete. Events guarded by the current statement
  belong to the taken action. The whole-statement ``complete()`` check
  still uses ``gaps``.
* ``allocation_gap_only`` means an ``ALLOCATE`` or ``DEALLOCATE``
  statement recorded only the general allocation gap. Other effects
  such as ``STAT=`` writes can still be present. The subject flag
  ``intrinsic_allocatable`` identifies a known intrinsic allocation
  target, including an allocatable component or a destination subject
  to reallocation on assignment. Reaching definitions checks the flags,
  all events and storage independence before preserving a local scalar
  across the operation.

For I/O, distinguish ``phase_error``, ``phase_eof`` and ``phase_eor``.
``effect_pending`` records possible asynchronous transfer;
``phase_completion`` describes a deferred outcome. ``unit_number`` is
a nonnegative literal unit or -1. ``transfer_id`` is the declaration
token of a simple ID variable, zero if absent or -1 if unresolved.
For a local or host namelist, READ reports possible definitions of
group members on success and undefinitions on error or EOF. WRITE
reports possible member reads. The group can span several declarations.

For a potentially unnecessary function operand of logical AND or OR,
``phase_completion`` refers to completion of the expression. An actual
that the function could define can have a possible implicit undefinition
at this phase, independently of whether the invocation occurs.

**Declaration and lifetime events.** Use ``phase_initial`` from
``flint_effects`` for one-time initial state.
For example, querying ``integer :: n=1`` gives an initial definition of
``n``. Querying the procedure header again does not repeat that write.
A pointer initializer can instead establish association or disassociation.
DATA currently reports whole, explicitly declared nonpointer objects.
Initializing one array element can imply SAVE for the array without
establishing a definition of every element.

On a procedure or BLOCK opening, ``phase_entry`` can describe default
initialization of components of unsaved locals. A procedure can also
initialize components of an INTENT (OUT) dummy. Inspect the component
selections: a definition of ``x%n`` alone cannot establish that all of
``x`` is defined. A component initialized with intrinsic NULL() produces
``effect_disassociate``. The workspace reuses local declaration facts
across queries in the same semantic view, including out-of-order queries.

For finalization,
``effect_finalize`` can be accompanied by possible implicit invocations
whose tokens point into a local FINAL declaration. This includes
local parent types and types identified by TYPE IS. END BLOCK, RETURN
and procedure END use ``phase_termination`` for cleanup of unsaved
locals. RETURN includes each enclosing BLOCK before the procedure.
Look for ``effect_invalidate`` on local pointers, possible
``effect_deallocate`` on allocatables and ``effect_undefine`` on
ordinary locals. Dummy arguments and function results are excluded.
Resolved EXIT and CYCLE targets limit cleanup to the BLOCK scopes
that the transfer leaves. A local allocatable coarray can also
produce a synchronization event.
For locally resolved derived types, component selections identify
possible deallocations within the enclosing object. Recursive
components, dynamic types and other early transfers can leave gaps.
For unsaved named common
the event is possible, since prior writes and other active scopes
matter. Saved members and nonpointer blank common are excluded.
These local inquiries retain ``gap_alias`` for unresolved storage
relationships and ``gap_statement`` for other termination effects.

Intrinsic inquiries distinguish ``effect_type`` and ``effect_length``
from shape and value reads. Standard generic subroutine calls use
argument names and positions to identify operations. For example,
``call move_alloc(to=b,from=a)`` reports ``effect_transfer`` on both
objects and possible deallocation of the old target. Global events
include clock, random generator, command and environment effects.
These rules do not validate every argument constraint.

Use ``overlap(idx,result,left,right)`` from ``flint_flow`` with two
subject indices from the same inquiry. The answer describes selections
before masking: ``overlap_shared``, ``overlap_disjoint`` or
``overlap_unknown``. For example, ``a(1:9:2)`` and ``a(10:2:-2)``
are disjoint. Distinct declaration names alone leave overlap unknown.
Within one execution of a loop statement, ``a(i)`` and ``a(i+1)``
are disjoint, while ``a(i+1)`` and ``a(1+i)`` share an element.
``a(i)`` and ``a(j)`` can coincide even for different loop indices.
One disjoint dimension suffices for ``a(i,k)`` and ``a(i-1,m)``.
These answers do not compare different iterations: the element
written as ``a(i)`` may be read as ``a(i-1)`` on the next iteration.

For two statements, keep separate ``statement_effects`` results from
the same semantic index and selected view. Use
``iteration_overlap(idx,r,left,s,right,opening)`` from ``flint_flow``.
``left`` indexes ``r%subjects`` and ``right`` indexes ``s%subjects``.
Pass the common loop's opening statement number from the composed view
(``controls(k)%opening``). For example::

    do j = 1, m
      do i = 2, n
        a(i,j) = b(i,j)
        x = a(i,j)
        y = a(i-1,j)
      end do
    end do

For the same iteration of the inner loop, the write shares an element
with the read in ``x`` and is disjoint from the read in ``y``. For the
same iteration of the outer loop alone, both answers are unknown:
the two statements could execute with different values of ``i``.
A ``DO CONCURRENT`` iteration fixes all indices in its header, including
in the mask. Bounds are evaluated outside that iteration.

The query compares selections assuming the same underlying storage.
It does not establish that both statements execute, that storage remains
allocated between them, or that one write reaches a particular read.
Unrelated loops and incompatible snapshots give ``overlap_unknown``.

To vary the loop iteration, import ``iteration_distance``, ``distance_info``
and the ``distance_*`` status constants from ``flint_flow``. Supply the
same subject indices and composed opening statement as above::

    type(distance_info) :: d

    d = iteration_distance(idx,r,left,s,right,opening)
    if (d%status == distance_candidate) print *, d%axes%distance

For the write to ``a(i,j)`` on the left and the read of ``a(i-1,j)``
on the right, varying the inner loop gives distance +1. The right access
can touch the written element one iteration later. Reversing the arguments
gives -1. Zero means the same iteration. Distances count iterations in
loop order: for ``do i = 10, 2, -2``, a write to ``a(i)`` and a read
of ``a(i+4)`` give +2. A read of ``a(i+1)`` cannot match that write.

By default, enclosing iterations stay fixed. To vary a nest, use
``iteration_distance(idx,r,left,s,right,inner,outermost=outer)``.
For the two-dimensional example the result is ``[0,1]`` in outer-to-inner
order (``j``, then ``i``). A ``DO CONCURRENT`` contributes one axis per
index in header order. For these axes the sign describes coordinates
only; Fortran imposes no sequential order on the iterations.

Check ``d%status`` before using the vector:

* ``distance_candidate``: all selected axes have a consistent signed
  distance. Masks, branches, symbolic bounds and other effects can still
  prevent the pair from executing or a value from reaching a read.
* ``distance_disjoint``: no pair matches under the selected assumptions.
  This includes incompatible strides, conflicting offsets on the same
  index and distances outside a known trip count.
* ``distance_unknown``: no unique vector was established. Examples
  include missing axes, unrelated indices and nonliteral steps. When
  an outer iteration changes, a symbolic inner start can also change.

When allocated, each entry of ``d%axes`` identifies its ``opening`` and
``index_token``. ``step`` is zero when unavailable and ``trips`` is -1
when unknown. ``concurrent`` identifies a concurrent axis. A constrained
axis records ``index_delta`` (right index value minus left); ``known``
means the conversion to iteration count succeeded. ``d%partial`` marks
an incomplete solution with at least one subscript constraint. A zero
index delta excludes that axis as the first differing iteration when
enclosing iterations are fixed. Only use the complete
vector for ``distance_candidate``. This query does not decide which
access is a read or write, or establish that a loop is safe to parallelize.

``storage_group`` identifies a shared starting position for base objects.
Subjects with the same nonzero ``storage_sequence`` can be compared
by ``storage_offset`` and ``storage_units`` when both are nonnegative.
These identities are view-local. The alias gap remains for associated
storage. For example, given ``equivalence(a(2),b(1))`` with default
integer ``a`` and default real ``b``, defining ``a(4)`` undefines
``b(3)`` when the bounds establish those positions. An implicit
element can retain written selectors from the EQUIVALENCE statement.
For a calculated selector with no source site, the bounds describe
the index and the selector token span is empty.
Vector subscripts, indirect targets and unresolved bounds can also
leave the answer unknown. Work on unequal strides is bounded.

``call summarize(idx,units)`` from ``flint_flow``
allocates a ``type(procedure_summary), allocatable :: units(:)`` result.
Each ``opening`` identifies a scope in the composed view. Test
``btest(units(i)%direct,effect_io)`` for local operations and
``btest(units(i)%reachable,effect_io)`` for the union over resolved
local call edges, including recursion. For linked indexes, collect
summaries separately while each view is selected, concatenate the
arrays from the same link, then ``call propagate(units)`` from
``flint_flow``. This uses project identities across source files,
including renamed imports.

Summaries include procedure entry and END effects, including possible
calls to FINAL subroutines at END. They exclude ``phase_initial``.

For explicitly declared dummies, ``units(i)%arguments(d)`` gives the
effects on dummy position ``d``. Its ``direct`` mask excludes permissions
inferred solely from a callee's intent. ``reachable`` adds operations
through forwarded arguments, using the selected interface's dummy map.
``selected`` marks operations that can apply to a selection or masked
subset. For example, if ``relay(a)`` calls ``put(y=a(2))`` and ``put``
defines ``y``, the definition is reachable on a selection of ``a``.
Writes to a VALUE copy do not propagate back. These masks describe
possible operations, with no claim that the entire argument is defined
on return. Missing bodies, pointer targets, unreachable code and effects
on other storage still require separate analysis.

``units(i)%storage(:units(i)%nstorage)`` records named module storage
when ``nstorage`` is positive. Each entry has ``direct``, ``reachable``
and ``selected`` operation masks. A linked entry's ``owner`` and
``slot`` are the binding's ``object_owner`` and ``object_slot``;
renames preserve this pair. In a standalone file ``owner`` is zero
and ``slot`` is a declaration token. The same entry can include both
a direct read and a definition through a forwarded argument. A zero
mask can occur for a forwarded object whose callee has no known effects.
Missing bodies and unresolved targets still leave gaps.

For asynchronous I/O, advance a ``type(transfer_cursor)`` from
``flint_flow`` with ``call io%advance(idx,result)`` in statement order.
On WAIT, ``io%candidates(:io%count)`` gives possible initiating
statement numbers when ``count`` is positive. Matching assumes a
successful straight-line path, literal units and, for a specific
WAIT, an unchanged simple ID variable. Unit-wide WAIT consumes all
tracked candidates on that unit. Unsupported statements, branches
and gaps can discard history. Zero matches cannot prove that no
transfer is pending. Call ``io%reset()`` before switching views.

For a data graph with optional loop summaries, use the combined inquiry::

    use data_dependencies, only: data_graph
    use loop_dependencies, only: loop_summary, analyze_dependencies
    type(data_graph) :: deps
    type(loop_summary), allocatable :: loops(:)

    call analyze_dependencies(idx,g,deps,loops)

Omit ``loops`` for the graph alone. For a linked view, supply
``file_id=`` as described below. Both forms share one pass through
the reachable statements for scalar and array effects. Loop summaries
index the returned graph's edges. Check ``allocated(deps%nodes)``
before using the results. For separate reaching results and a data
graph in one pass, use ``analyze_data_dependencies(idx,g,info,deps)``
from ``data_dependencies``.

For `vectorization advice <cli.rst#vectorization-advice>`_, import
``analyze_vectorization`` and ``vector_advice`` from ``vectorization``.
With the same declarations as above, add::

    type(vector_advice), allocatable :: advice(:)
    call analyze_vectorization(idx,g,deps,loops,advice)

``advice(i)`` describes ``loops(i)``. Both arrays are unallocated when
the analysis is unavailable. Supply ``file_id=`` for a linked view.
Pass ``strict_ieee=.true.`` to include IEEE warnings in review
priorities. The default preserves ``advice(i)%ieee`` and the loop's
warning records while treating these warnings as informational.
The query requests ``accesses=`` from ``analyze_dependencies`` to extract
``indexed_access`` records before the array pass releases its saved
effects. It matches each subscript to the header's index token, including
separate axes of a concurrent loop. Ordinary dependency queries skip
this extraction. ``axes(:)%trips`` uses -1 for unknown counts and
``axes(:)%step`` uses zero for an unavailable step.

``advice(i)%reductions`` contains one ``reduction_candidate`` per
recognized accumulator. ``action`` identifies the assignment and
``token`` the carried read. ``operation``, ``value_type`` and
``element`` describe the pattern. ``caution()`` returns a numerical
review note. The inquiry inspects the typed right-hand side of a
carried self-dependency without changing the graph or loop summary.

For a scalar query, import ``reaching_info`` and ``analyze_reaching`` from
``reaching_definitions``. Call ``analyze_reaching(idx,g,info)`` with a
validated graph from ``control_flow::build_flow`` and a semantic index built on the same primary view
(including expanded statements). For a linked index, pass ``file_id=`` with
the same file number used for ``analysis_set%select_file``. Keep the set
alive and the view selected throughout the query. A project object is
eligible only when its origin matches both this file and the local
declaration token. ``idx%matches_declaration(binding,file_id)`` applies
this check for both scalar and array searches. A match permits use of
the token as a lookup key; it says nothing about possible aliases.
Omitting ``file_id`` excludes objects with project
identities. ``info%reads`` records action IDs,
read and declaration tokens, possible defining action IDs and the
``entry`` and ``unknown`` flags. ``info%barriers`` contains action IDs
with incomplete effects. A direct array or component assignment can be
a barrier for one read and harmless for another. The analysis checks
the root declaration and consults ``idx%attributes`` for evidence that a
different scalar is local to the same procedure. It caches this evidence
for the duration of the query. Unallocated arrays mean analysis was unavailable.
See `reaching definitions <cli.rst#reaching-definitions>`_ for scope and
examples. The search starts immediately before each read, follows
predecessors once per action per query and stops each path at a definite
definition of the requested scalar.

``info%local_writes`` records whether each reachable action confines its
definitions to independent local array elements and counted loop indices.
The loop summary checks the entire construct before treating indirect
array reads as warnings. The declaration inquiry's
``association_incomplete`` flag separates missing storage or attribute
evidence from uncertainty about automatic lifetime. A bound such as
``g%n`` can leave lifetime unresolved while the destination's local
identity and absence of ``TARGET`` are known.

The graph and its results carry a ``flow_origin``: the source snapshot
and the first, last and closing statements passed to ``build_flow``.
Dependency queries reject mismatched origins or source snapshots by
leaving result arrays unallocated. Keep using the same graph and linked
context; the origin does not track edits to the graph or a change of
providers with unchanged primary source.

For an uncertain read or a loop header input, ``invariant_opening`` identifies the outermost
enclosing loop verified to leave the scalar unchanged. Zero means no such
evidence. The check requires an independent local and excludes definite
and possible writes anywhere in the reachable construct. The ``unknown``
flag still describes the original reaching search.

``info%writes`` records each tracked write's action, token and declaration.
For perfectly nested counted loops, ``reset_opening`` can identify
the outermost verified loop where the independent
inner counter is initialized before use. Zero means no such evidence.
This applies only to the loop summary; write ordering in the procedure
graph retains its original uncertainty.
Its ``definitions`` are previous writer action IDs and ``reads`` are
indices into ``info%reads`` for intervening reads. ``unknown`` applies to
previous writes and ``reads_unknown`` to intervening reads. For example,
pure calls can have unknown reads even when writes are ruled out.
Pass ``include_writes=.false.`` to skip write searches and leave
``info%writes`` unallocated, as the ``--reaching`` report does.

``independent_local`` identifies writes eligible for further checks
for private temporaries. ``info%stores`` is indexed by action. A
nonzero ``opening`` marks the outermost counted loop with an isolated
pointer destination. ``token`` identifies the destination and
``indices`` gives its loop index tokens in subscript order.

Use ``data_graph`` and ``build_data_graph`` from ``data_dependencies``
to convert these results into scalar dependencies. Pass the
same flow graph and its reaching results to
``build_data_graph(g,info,graph)``. ``graph%nodes`` is a compact list:
``node%action``, ``edge%source`` and ``edge%target`` index ``g%actions``,
not the compact list. Action 1 represents entry. ``edge%kind`` is
``RAW``, ``WAR`` or ``WAW``. ``edge%token`` identifies the read for RAW
and WAR, or the destination write for WAW. ``edge%write_token`` is the
destination write for WAR and WAW, zero for RAW. Omitting the write
searches produces only RAW edges. Unallocated graph arrays
mean analysis was unavailable; allocated empty arrays mean the graph
has no tracked actions or barriers.

Pass ``build_data_graph(g,info,graph,idx,file_id)`` to append loop array
dependencies. Use the same expanded semantic index as ``analyze_reaching``
and supply the defining file ID for linked locals. The array pass collects
its own reads and writes. ``node%array_access`` marks detected array
accesses and ``node%array_unknown`` flags incomplete analysis.
When allocated, ``node%array_issues`` records a ``token`` and ``cause``
per finding. For each enclosing loop, include findings whose inclusive
``first:last`` range contains its opening statement number. A range
with ``last=0`` affects the graph only. These records replace
``unresolved_through``, ``unresolved_loops`` and ``concurrent_conflict``
in the experimental native API. Array edges
have allocated ``edge%axes`` in ``iteration_distance`` order, oriented
from ``edge%source_token`` to ``edge%target_token``. These edges describe
possible ordering constraints within a common nest; see the CLI data
dependencies section for limitations.

The graph can refine a partial ``iteration_distance`` result in a
counted nest. ``start_token`` identifies a possible lower-bound input
in a simple name or a name with a literal offset. ``invariant_start``
requires matching reaching evidence for the affected loop. When a
statement revisits an element along one omitted axis, the graph can
select a representative distance of one there. That axis retains
``constrained=.false.`` and the edge has ``unknown=.true.``. A WAW
edge between successive executions of one store uses the same source
and target token. The standalone distance inquiry still requires a
unique solution for ``distance_candidate``.

Use ``loop_summary`` and ``analyze_loop_dependencies`` from
``loop_dependencies`` for a per-loop view. After building the graph
with ``idx`` and write searches enabled, pass
``analyze_loop_dependencies(idx,g,info,graph,loops)`` an allocatable
array of ``loop_summary``. ``header`` and ``issues(:)%action`` index
``g%actions``. ``carried`` contains indices into ``graph%edges``.
Inspect ``issues`` even when ``status`` is ``carried``. An array issue
has a positive ``token``; ``cause`` qualifies ``array-unknown``.
``warnings`` uses
the same action and reason fields for IEEE effects and uncertain incoming
scalars. Warnings do not determine the storage status. The result is
unallocated when analysis is unavailable. The summary covers reachable
source ``DO`` constructs, including ones without a reachable back edge.
``graph%loop_ready`` requires both the array pass and write searches.
A scalar-only or read-only graph leaves the loop result unallocated.

For a ``type(flow_cursor) :: cursor``, call ``cursor%advance(idx,result)``
after each inquiry in source order. ``cursor%previous(i)`` gives a
primary statement number for a tracked read event or zero when unknown.
Simple whole-object assignments and direct pointer associations are
tracked within a straight-line block. A bare variable in ASSOCIATE
can supply the original declaration identity through nested names.
The written name remains available in ``alias``. A simple array selector
retains the bounds from the ASSOCIATE opening. The cursor can also
track a single literal index or triplet, including a write through a
pointer associated with that section. It reports the last write only
when that write covers the entire read. Single-line and block IF
preserve unaffected definitions at the join. A definition in an arm
can reach a later read in that arm; changing an object in any arm
discards its unique writer at the join. Labels, other branches,
calls, more complex selections and missing evidence can end the chain. Reset with
``call cursor%reset()`` before switching views. See
`tests/effects.f90 <../tests/effects.f90>`_ for executable examples and
the `Effects review <effects-review.rst>`_ for the broader coverage goals.

Argument validity
~~~~~~~~~~~~~~~~~

After ``idx%infer`` or ``idx%expression``, inspect the reference node's
``bindings(i)%argument_status``. ``flint_semantics`` exports
``arguments_valid``, ``arguments_invalid`` and ``arguments_unknown``.
``arguments_unchecked`` is the initial value after binding and remains
on nodes without a checker. The intrinsic checkers cover ``PRESENT``,
``ALLOCATED``, ``ASSOCIATED``, ``KIND``, ``RANK``, ``SHAPE``, ``SIZE``,
``LBOUND``, ``UBOUND``, ``ALL``, ``ANY``, ``COUNT``, ``SUM``, ``PRODUCT``,
``MAXVAL`` and ``MINVAL``, plus the elemental mathematics families in
`the intrinsic inventory <intrinsics.csv>`_.
Use ``argument_status_label(status)`` and
``argument_reason_label(bindings(i)%argument_reason)`` for display.
Reason zero gives an empty label. A known contradiction takes precedence
over missing information; only the first contradiction is recorded.
When the status is unknown, the reason identifies the first missing
fact. Further checks on the same call may also lack evidence.

For explicit interfaces, ``actual_unknown`` and ``dummy_unknown`` refer
to the types of the supplied expression and declared argument respectively.
``derived_compatibility`` and ``procedure_dummy`` identify compatibility
checks on derived types and dummy procedures. ``sequence_association``
means Flint could not establish whether an actual supplies the sequence
of elements required by an explicit-shape or assumed-size dummy.
An assumed-size dummy takes its size from the actual argument. For
explicit shape, Flint compares resolved element counts, including
strided sections and a starting element with literal subscripts in
array element order. ``sequence_short`` means the available count is known
to be insufficient. Character storage units and general sections
still require additional analysis.

``kind_unknown`` indicates insufficient evidence about a kind, while
``kind_mismatch`` records a contradiction. For a linked procedure, Flint
can follow a named kind through host association, USE renames and
re-exports to the same parameter declaration on both sides of a call.
Two distinct parameters may have equal values, so distinct declarations
alone cannot establish a mismatch.

The native API defaults to ``processor_model()`` with no target
assumptions. Pass ``processor=gfortran_model`` to ``idx%build`` or
``idx%resolve_declarations`` for the CLI defaults. Both names are
exported by ``flint_semantics``. To supply a custom model::

    type(processor_model) :: target
    character(:), allocatable :: message
    logical :: loaded

    call target%load('target.toml',loaded,message)
    if (.not.loaded) error stop message
    call idx%build(file,types=.true.,processor=target)

The index copies the model. A failed load leaves the previous model
intact. ``facts(i)%kind_value`` is zero when unresolved. Explicit
positive numbers can be known even without a profile. With a profile
Flint also follows simple scalar integer PARAMETER aliases to decimal
literals and supported intrinsic module constants. ``kind`` and
``kind_owner`` retain their symbolic meaning. Linked summaries remain
independent of the model; inspect inferred facts for target values.
``facts(i)%inquiry_value`` gives the positive selector returned by
``kind`` or a supported ``selected_*_kind`` call, or zero when unavailable.
The kind of the integer result itself remains in ``kind_value``.

``facts(i)%char_length`` is the number of characters per element, or
``-1`` if unknown. Zero denotes a known empty string. This length can
follow a declaration across imports and renames. It is independent of
the array rank and the storage size of a character.
The model provides ``select_integer(r)``, ``select_real(p,r,radix)``,
``select_logical(bits)`` and ``select_character(name)``; supply lowercase
character set names and use radix 2 for the binary real table.

Check each call separately. In ``size(1)+1`` the invalid argument
belongs to the inner reference. Both the reference and the addition
can still have scalar integer results in ``facts``. The status describes
the procedure's argument requirements given the inferred operands;
it does not certify the whole expression or target kind support.

For a rank-two real ``a``, ``sum(a,x)`` has a scalar result when ``x``
is logical and a rank-one result when ``x`` is an integer scalar. If
both forms are possible, ``facts(i)%rank`` is −1 and the category and
kind of ``a`` remain available. For a vector both alternatives are scalar.
An explicit ``mask=x`` or ``dim=x`` fixes the argument position.

Low-level source analysis
-------------------------

By default ``analyze_file`` reads includes afresh on every call. To share
header bytes and failed probes across workers, point ``options%cache`` at
a ``header_cache`` target for one immutable set of inputs. Use a fresh
cache after changing files or include search paths. The ordinary cache
holds up to 32 small headers or misses. For multi-pass analysis set
``cache%pinned=.true.`` before the first read to retain every successful
and failed include probe. ``analyze_buffer`` rebuilds the index and macro
history from ``source_file%text`` using that cache and the same options.
Any views borrowed from the previous index expire at this point.
If the refresh fails, the bytes remain available but the index and
macro history are cleared. Check ``ok`` before borrowing another view.

Semantic views carry a reproducible fingerprint of the path, bytes,
standard mode, selection mask and preprocessing inputs, including
initial definitions, include paths and recursively loaded header bytes.
Reconstructing the same input without retaining header tables is valid.
The fingerprint detects accidental stale reuse; writes still compare
the actual source bytes. Relink after changing a project input: matching
one file does not establish that its providers are current.

Macro history records ordered definitions and undefinitions at byte
offsets. An empty replacement differs from an undefined macro. Nested
include changes take effect at the include site in directive order.
Each captured header maps local byte offsets to versions of the same
translation-unit history. A checkpoint identifies the last visible
event at the first active line or after a change, including changes in
nested includes. Re-including a header can give it a different timeline.
An expansion workspace indexes ordered events by case-sensitive name
once for the header pass. Expansion looks up the latest visible event
at use, including for split identifiers before continuation assembly.
Compiled bodies contain view-local offsets and are discarded between
headers; the workspace belongs to a single worker. Binding summaries
reuse one temporary header index. Request the optional ``project_map``
when source annotations need all the header views.

The physical index keeps every lexeme, including fragments separated by
continuations, in ``ends`` and ``kinds``. ``tokens`` counts physical token
fragments. Rescanning compacts the assembly arrays in place; use the size
of ``logical_tokens``'s ``lo`` array for the logical token count. Fixed
form uses a separate spelling buffer because blanks within a token
can disappear and continued literals can gain implicit blanks. The returned view must
not outlive its source; declare the owning ``source_file`` with ``target``.
Use ``lo`` and ``hi`` for spelling in the view,
and ``source_lo`` and ``source_hi`` for the covering range in the original file.
That range can contain continuation markers, comments and line breaks.

``classify`` allocates ``statement%decl`` only for recognized declarations.
``symbols.f90`` looks up declared names in one token view. ``entity_ref``
identifies the owning scope, declaring statement, declarator within that
statement and name token. A zero statement indicates no match. The
``callable`` flag is independent of whether a name is a dummy argument
or component. References are local to their view; token numbers cannot
be transferred between logical and macro-expanded views.

``project.f90`` exposes the project API without the CLI or documentation
modules. For a first read, follow one file through these modules:

* ``project_summary`` collects declarations and reference sites in ``summarize``.
* ``project_link`` connects scopes in ``collect_project``, binds sites
  and optionally builds the call graph.
* ``project_resolution`` follows local declarations, USE and host
  association in ``resolve``. Only CALL and parenthesized designators
  can fall back to a global procedure. A module export is always looked
  up lexically, even when the importing site is a CALL.
* ``project_reader`` checks the selected source snapshot before projecting
  the linked results onto that file's tokens.

``project_model`` defines the records shared by those stages.
``project_names`` maintains the ordered name sets used for object slots.
To trace a particular step with Flint, try
``build/flint calls project_link::collect_project src``.

``summarize`` copies per-file semantic facts from a semantic view into a
``project_file``. Supply the captured macro history to include header
declarations. The optional ``project_map`` retains statement and scope
correspondence for source annotations. The summary survives release of
the source buffer. ``collect_project`` links summaries into project-wide
units, including resolved calls and generic specifics. Its unit pointers
borrow the input summaries and the external group; keep both targets alive
while using the linked index.
Each procedure retains individual candidate sites with physical offsets,
semantic token indices and lexical scopes. Each site's inclusive ``first``
and ``last`` index its original spelling in ``unit%spellings``.
A BLOCK can introduce a binding
without becoming the caller. ``project_unit%bindings(j)`` corresponds to
``unit%sites(j)`` even for repeated references. The site's integer ``form``
describes the source occurrence. Use the named constants from ``project``:
``site_call`` (CALL), ``site_designator`` (a name followed by parentheses),
``site_operand``, ``site_import``, ``site_extends``, ``site_type`` and
``site_dispatch`` (a component call). These replace the former single
characters C, F, V, I, E, T and D respectively. A designator may resolve
to an array reference. ``binding_result`` distinguishes
data, procedures, intrinsics, indirect procedures, derived types, ambiguous
references, opaque imports and unknown names. Project object identities use
the owning unit and object slot. ``file_bindings`` maps these answers back
to one semantic view, retaining statement indices only for declarations in
that file. A token indexes a slot in the per-file map; only candidate
occurrences need full binding results. ``calls`` collapses repeated edges
after lookup. Module export
lookups are cached during linking. Typed readers retain the cache for
later queries. Large sibling lists are indexed
by folded spelling. Edges are deduplicated by identity before a stable
sort on the displayed label.

``file_bindings(entries,file,view,map,ok)`` rejects stale inputs or
inconsistent sites with ``ok=.false.`` and no partial map. A matching
file with no sites succeeds. Before using token numbers with a retained
map, check ``map%valid_for(view)`` once per view. ``propose_spacing``
and ``diagnose`` do this on entry and return ``ok=.false.`` with no
edits or findings on mismatch, even for a projected map with zero sites.
A default ``binding_map()`` explicitly selects local-only lookup.
``map%at(token,answer,covered)`` distinguishes
an uncovered token from a covered but unresolved name (``unbound``).
``summarize(..., operands=.true.)`` also collects potential operands for
the addition check, including declaration initializers with addition
chains. This is a selective reference index, not a list of
every identifier. For lexical search, use the original logical tokens.

Use ``view%occurrences(statement,left,right,hits)`` with the physical
range of a logical name. A discarded macro argument has no occurrences;
a duplicated one can have several. ``map%project_binding(hits,answer,status)``
returns ``projected`` only for consistent known bindings. Other statuses
are ``uncovered``, ``unresolved``, ``conflicting`` and ``nonprojectable``.
The last includes opaque expansions, empty results and stale views.
A single-token alias supplies lookup context only. A projected binding
does not make the invocation range a replacement target. Comma spacing
uses this check for expanded function references and edits physical gaps;
ordinary unexpanded references can still use local formatting heuristics.

``source_edits`` in ``edits.f90`` applies a batch to the original byte
array without modifying it. Each ``edit(first,last,replacement)`` uses a
zero-based, half-open byte range. Equal offsets insert bytes; an empty
replacement deletes the range. Edits must be ordered and disjoint.
Insertions at the same position retain their order and must precede a
replacement starting there. The optional integer ``tag`` is caller metadata.
When the count is unknown, ``edit_batch%append`` grows the storage on
demand. Pass the populated slice ``batch%items(:batch%count)`` to the
engine once the batch contains edits.

``validate_edits`` checks the batch and can return the final size.
``apply_edits`` validates before allocating a result. ``verify_edits``
checks that the result contains exactly the requested replacements and
all intervening original bytes. This is byte verification, not a check
of Fortran semantics. ``source_diff`` in ``diff.f90`` verifies the batch
and result before writing a unified patch to a supplied output unit.
Patch headers quote spaces, tabs, double quotes and backslashes for GNU
``patch -p0 --binary``. Other ASCII control characters in a pathname
cause an error before that file's patch is emitted.
It tracks complete unchanged lines across insertions and deletions.
Patch records use LF, retaining CR bytes as source data. The formatter
handles rule diagnostics and file replacement separately.

Physical lexeme arrays
~~~~~~~~~~~~~~~~~~~~~~

``index_source`` returns the lexeme count in ``counts(4)``. Lexeme ``i``
ends at ``ends(i)`` and begins immediately after the previous lexeme.
``kinds(i)`` records its spelling category; ``inactive_bit`` marks excluded
source without erasing it. Only ``code_token`` enters the active token
index. Disabled lines that cannot be scanned are retained as opaque text.
LF, CRLF, CR, a UTF-8 BOM and a missing final newline are preserved.

In Fortran, token ``i`` and token ``i+1`` share one gap. Get its inclusive
range in the lexeme arrays with::

    call liminal_range(ends(:counts(4)), hi(:counts(1)), i, first, last)

Use gap zero for leading material and gap ``counts(1)`` for trailing
material. A source with no active tokens consists entirely of gap zero.
An empty gap has ``first > last``. The CLI releases the buffers after
processing each file; the library caller controls their lifetime.
