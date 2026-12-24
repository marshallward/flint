Flint native CLI reference
==========================

For a walkthrough using the bundled Fortran files, start with the
`quick example <../README.rst#try-it-on-the-included-example>`_.
Run ``flint COMMAND --help`` for the options and exit statuses of a command.

* `Installation <#standalone-fortran-cli>`_ and `tab completion <#tab-completion>`_.
* `Finding names <#finding-names>`_, `outlines <#reading-an-outline>`_
  and `project statistics <#project-statistics>`_.
* `Project navigation <#project-navigation>`_ and `macro inventory <#macro-inventory>`_.
* `Source files and preprocessor branches <#source-selection>`_.
* `Formatting <#native-formatter>`_ and `documentation <#native-documentation>`_.
* `Statement tags <#statement-tags-and-declaration-spans>`_ and
  `lexemes <#lossless-source-and-liminals>`_.
* `Frontend library <#frontend-library>`_ and `Python interface <#python-interface>`_.

Standalone Fortran CLI
----------------------

On Linux with glibc, install GNU Make, GNU Fortran 10 or newer or Intel
``ifx`` with OpenMP, a C compiler and the usual system development headers and tools.
The native build uses ``awk`` to embed the rule explanations.
From the repository root, build and install without Python::

    make
    make install
    export PATH="$HOME/.local/bin:$PATH"
    flint --help
    flint format --help
    flint docs generate --help

``make install`` installs ``~/.local/bin/flint`` and shell completions under
``~/.local/share``. Use ``make uninstall`` to remove them. Override ``PREFIX``
for both commands to choose another installation prefix, or use ``DESTDIR``
for package staging. To run directly from the checkout, substitute
``build/flint`` for ``flint``.

``make check`` (also available as ``make check-native``) builds the
executable, runs the Fortran tests and indexes the bundled fixtures
without Python. Run ``make check-integration`` for the Python integration
and comparison tests. To choose a compiler when
several versions are installed, for example::

    export FC=gfortran-10
    make -j4 check
    make install

For Intel Fortran (tested with ``ifx`` 2026.0 on x86-64 Linux), load your
site's oneAPI compiler module or initialize the environment in Bash::

    source /opt/intel/oneapi/setvars.sh
    export FC=ifx
    make -j4 check
    make install

The installed executable needs the Intel runtime libraries, including
``libiomp5.so``. Load the same environment when running Flint if those
libraries are not on the system library search path.

Command-line assignments such as ``make FC=gfortran-15 CC=clang``
override environment settings for that invocation. The build checks
OpenMP support by compiling and linking a small program.
It rebuilds objects and module files when the selected compiler, version
or compile flags change. Use a distinct ``OUT`` directory for concurrent
builds; relative paths are resolved from the repository root.

Use ``make -j install`` to compile independent modules in parallel and
install in one step. Subsequent builds recompile changed sources and
their dependents. For example, editing ``help.inc`` rebuilds the CLI
and its entry point before linking. Run ``make clean`` to remove native build
products while keeping the installed executable and shell completions.

``flint --version`` reports the version in the root ``VERSION`` file.
Development builds from Git append the abbreviated revision and mark
changes to tracked files with ``-dirty``. Use ``make VERSION=...`` to
override the version string when packaging.

Frontend library
----------------

``make frontend`` builds just the internal ``libflint_frontend.a`` archive
and its Fortran modules. ``frontend.f90`` owns per-file analysis. A
``source_file`` retains the original bytes, preprocessing history and
index. Callers request physical units, a semantic view or captured include
files as needed. ``tests/frontend.f90`` uses the archive directly.
The optional Python scanner uses the separate ``libflint_scan.so``.

Native command consumers
~~~~~~~~~~~~~~~~~~~~~~~~

The experimental ``flint_*`` modules are also available to independently
compiled Fortran programs. Build a small dependency reporter with::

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
  ``call idx%build(file)``, iterate ``s=1,idx%count()`` and inspect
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
  ``project%build(paths,config,ok)`` with a ``type(string)`` array.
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
  Status zero means success, one means no match, and two indicates
  ambiguity or an invalid command.
* **Macro inventory.** ``flint_macros`` provides ``macro_index`` and
  ``macro_visitor``. ``call inventory%build(paths,ok,visitor)`` visits
  directives mentioning macro names in all branches. Omit the visitor
  to collect just ``inventory%keys``, ``totals`` and ``includes``.
  Use ``keys%n`` as the populated length of the name and count arrays.

``tests/analysis.f90`` shows both visitor implementations and exercises
these interfaces using just the archive. The semantic index borrows the
file and any supplied project lookup. Keep their targets alive and unchanged
while querying. Rebuild indexes in place; intrinsic assignment of objects
containing internal pointers does not rebase those pointers. For a linked
type lookup or formatting pass, ``flint_analysis`` also provides
``analysis_set``. The CLI captures one summary per file, links the set
once and reconstructs each file from its retained snapshot.

Example: MOM6 index case
~~~~~~~~~~~~~~~~~~~~~~~~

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

Low-level source analysis
~~~~~~~~~~~~~~~~~~~~~~~~~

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

Finding names
-------------

Search for an identifier or a chain of components, optionally showing
surrounding lines or emitting one JSON object per match::

    flint find area --json tests/fixtures/
    flint find 'grid%area' -C 2 src/

The second command also matches ``GRID % area`` and chains split over
continuation lines. Comments and string contents are ignored. Matches
are lexical: two scopes can use the same spelling for different objects.
Exit status is 0 for a match, 1 for no matches and 2 for an error.
The original ``--find``, ``--outline`` and ``--lexemes`` forms retain
their summary output.

Project navigation
------------------

Give Flint the directory containing both the definitions and the code
that uses them. For example, from the top of a `MOM6 checkout
<tracing-a-call.rst>`_::

    flint calls remapping_core_h src/
    flint callers remapping_core_h --depth 2 src/
    flint extends Recon1d --depth 7 src/ALE/
    flint uses VarMix_CS src/
    flint uses MOM_error_handler::MOM_error src/

``calls`` shows the procedures a routine calls, ``callers`` follows
the same links in reverse, and ``extends`` shows descendants of a
derived type. The trees show definition locations and expand one level
by default. Use ``--depth N`` for more levels or ``--ascii`` for plain
branches. ``[seen]`` stops a repeated traversal, including recursion.
An explicit ``CALL`` without a resolved target appears under ``calls``
as ``[unresolved]`` with the call location. For example, ``%reconstruct``
is a component call; the tree doesn't guess a runtime implementation.

``uses`` lists individual sites with their enclosing scopes and line
numbers, including explicit imports, resolved calls, type and class
declarations, extensions and recognized constructors. It follows import
renames. It is a selective index, not an exhaustive list of references:
it doesn't track arbitrary data objects, indirect targets or all
expressions. Use ``find`` to include unrelated or unresolved spellings.

Names ignore case. If several definitions match, use the qualified
name printed by Flint, such as ``geometry::area``. Select a build
with ``--cpp``, ``-I``, ``-D`` and ``-U`` if alternative branches
define the same entities. Use ``--json`` for one object per result,
including the path, line, name, kind, parent and depth. Status 0 means
the definition was found (even without references), 1 means no matching
definition, and 2 indicates ambiguity or another error.

Included procedures
~~~~~~~~~~~~~~~~~~~

``calls``, ``callers``, ``uses`` and ``extends`` follow project includes
in statement order. For example, if ``m.F90`` contains::

    module m
    contains
    #include <work.inc>
    end module

and ``src/include/work.inc`` defines ``subroutine step``, use::

    flint calls m::step -I src/include src/

The definition belongs to ``m`` and the result points to the line in
``work.inc``. A fragment of executable statements belongs to the enclosing
procedure. Repeated CPP inclusions use the macro definitions in effect
at each inclusion.

The project comprises the directories selected as source paths and the
parent directories of individually selected files, subject to ``--exclude``.
Flint checks resolved paths, so a symlink to an external file stays external.
``-I`` adds a search directory. To navigate definitions in a separate
include directory, also supply it as a source path.

CPP includes require preprocessing (``--cpp``, ``-I`` or ``-D``).
Fortran ``INCLUDE 'name'`` works independently of CPP. Flint looks in
the including file's directory and then the ``-I`` directories. It reads
the included Fortran without expanding CPP macros inside it.

Macro inventory
---------------

The ``Preprocessor`` count in ``index --extended`` measures physical
lines, including ``#include``. To see which names control branches,
inspect the directives themselves::

    flint macros src/
    flint macros USE_BASE_CLASS_REMAP src/ALE/

The table counts conditional mentions, definitions and undefinitions
by case-sensitive name. **Before set** counts mentions in conditions
before a top-level ``#define`` or ``#undef`` of that name in the same
file. These are candidates for externally supplied settings. For example,
MOM6 tests ``USE_BASE_CLASS_REMAP`` twice but explicitly undefines it
first. Passing ``-DUSE_BASE_CLASS_REMAP`` won't enable that code.

This is a source inventory across all branches. It doesn't evaluate
conditions, expand replacement lists or follow includes. An included
header or a conditional definition may change the value a test sees.
Pass header files explicitly to inventory their own directives.
``--json`` emits one object per name, or one per matching occurrence
when a name is given. An existing path takes precedence over a macro
name; use ``./DIR`` to make a directory argument explicit.

Project statistics
------------------

``flint index src/`` summarizes physical size, statement counts and
program units, including main programs without a ``program`` statement.
``flint index --extended src/`` also classifies
statements to count types, interfaces and declared entities. The original
``flint PATH`` shorthand keeps its one-line summary with token counts.
Its ``unit headers`` count includes only explicit headers.

Use ``--json`` with either index report for a single object with exact
byte counts and zero categories included. ``active`` is true when
preprocessing selects branches for statements, headers and declarations.
Physical lines and bytes always cover the complete selected files.
Each physical line is counted once: blank, comment-only, preprocessor
or code (including code with a trailing comment).

These are structural counts. Procedure headers include interface bodies.
Submodules and separate ``module procedure`` implementations have their
own counts. A list of specifics in a generic interface is not an implementation.
Dummy arguments are explicitly declared names matching the enclosing
procedure's argument list. A ``block`` declaration shadowing a dummy
argument counts as a local variable. Parameters use the ``parameter`` attribute.
Variables exclude these categories, type components and procedure
declarations, including typed ``external`` and ``intrinsic`` procedures.
Dummy procedures and procedure pointer components count as arguments
and components respectively. Counts use the source as written, without expanding macros
or adding declarations from included headers.

Reading an outline
------------------

``flint outline`` shows each file once, with line numbers and nested
scopes in source order. For example, ``flint outline tests/fixtures/geometry.F90``
prints::

    tests/fixtures/geometry.F90
    1  module geometry
    5  └── function area

Use ``--ascii`` for terminals without Unicode. ``--flat`` preserves the
original ``path:line:column: header`` listing for scripts, with one-based
line and byte column numbers. Only the tree includes derived types and
interface headings. Use ``--cpp`` to select active branches when conditional
compilation changes the nesting.

Both forms show ``program (unnamed)`` at the first statement of a main
program with no header. Flint requires a matching ``end`` or ``end program``
before inferring a main program, so a declaration fragment alone does not
create one. Even a file consisting of just ``end`` is a main program.

Native outline inquiries
~~~~~~~~~~~~~~~~~~~~~~~~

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

Tab completion
--------------

Press Tab after ``flint fo``, ``flint format --only ass`` or
``flint docs generate --markup`` followed by a space. Completion covers commands,
options, rule lists, enumerated values and paths. It never scans a project.

The installer uses the standard Bash, Zsh and Fish completion directories
under ``PREFIX/share``. It copies the scripts from ``completions/`` unchanged.
If your shell does not search that prefix, load the installed script directly
in your session or startup file (shown for the default prefix)::

    # Bash
    source ~/.local/share/bash-completion/completions/flint

    # Zsh, after compinit
    source ~/.local/share/zsh/site-functions/_flint

    # Fish
    source ~/.local/share/fish/vendor_completions.d/flint.fish

For tcsh, add this line to ``~/.tcshrc`` after adding ``flint`` to your
``path``. Adjust the prefix for a system installation::

    source ~/.local/share/tcsh/completions/flint.tcsh

Source selection
----------------

Paths default to the current directory. Directory searches visit files
in name order, skipping hidden entries and symlinks. They select free-form
``.f90``, ``.f95``, ``.f03``, ``.f08``, ``.f18`` and ``.f23`` files and
fixed-form ``.f``, ``.for``, ``.ftn`` and ``.f77`` files
case-insensitively. Explicit file arguments bypass extension filtering.
Use ``--`` before paths beginning with a dash.

The native frontend selects the form per file, defaulting to free form
for unfamiliar extensions. ``--fixed-form`` and ``--free-form`` override
the form for the entire invocation. Neither changes file discovery.
Included Fortran inherits the including file's form and line length.
CPP selection is independent: use ``--cpp`` or the usual ``-D``, ``-U``
and ``-I`` options, including for capitalized suffixes. Examples::

    flint index --extended src/
    flint outline tests/fixed/loops.f
    flint tag --json -L 6:8 tests/fixed/loops.f
    flint tag --fixed-form --access --json legacy.f90
    flint lexemes --fixed-line-length=132 solver.for
    flint find residual --free-form generated.f

In fixed form, columns 1–5 hold the label. A nonblank other than zero
in column 6 continues a statement, even across comments and blank lines.
The statement field ends at column 72. ``--fixed-line-length N`` accepts
7 through 4096, or 0 for unlimited lines without implicit padding.
Short records in continued character literals are padded to the selected
width. A tab in the first six columns advances to the statement field;
a nonzero digit immediately following it marks a continuation.
``lexemes`` retains ignored trailing bytes as ``sequence`` and a zero
in column 6 as ``initial``. Column-one ``C``, ``c``, ``*`` and ``!``
introduce comments. An exclamation mark in column 6 is a continuation.

Blanks outside literals can occur inside names, numbers and keywords.
For example, ``DO 10 I = 1,10`` starts a loop and ``DO 10 I = 1.10``
assigns to ``DO10I``. The scanner uses statement context to distinguish
common forms. It preserves Hollerith text in FORMAT descriptors and
recognizes legacy declarations such as ``COMPLEX*16`` without assuming
that a storage size is a Fortran kind number. Vendor dialects, debug
lines beginning with ``D``, and arbitrary macro-generated statement
boundaries are outside this support. ``format`` stops before writing
if the selection contains fixed-form files. Exclude those files when
formatting a mixed project.

For native callers, set ``options%form`` to ``'auto'``, ``'fixed'`` or
``'free'`` and ``options%fixed_length`` to the desired record width.
The optional Python scanner still expects free form.

``--standard`` (the default) checks for unsupported language extensions
after scanning. Currently this rejects ``Q`` exponents such as ``1.5Q2``;
it is not a full conformance check. Use ``--no-standard`` to accept these
literals and preserve their spelling. Raw commands check all branches.
With preprocessing enabled the check covers active code and macro
definitions. Free-form CPP headers are checked during preprocessing;
fixed-form header bodies are checked when composed for project analysis.
The low-level scanner always retains the original tokens and byte offsets.

``find`` matches identifiers and ``%``-separated component chains
case-insensitively. For example, ``GV%ke`` matches ``gv % KE`` and
``state%GV%ke`` but not ``GV%keep``. Spaces and Fortran line continuations
between tokens are ignored. A continuation inside a name, such as
``ar&`` followed by ``&ray``, matches ``array``. The location points to
the first fragment of the match; JSON names preserve case and omit the
continuation and intervening whitespace.
Matches are highlighted on terminals
unless ``NO_COLOR`` is set. Use ``-C N`` for context or ``--json`` for
one JSON object per occurrence (path, line, column and original name).
The exit status is 0 for matches, 1 for no matches and 2 for errors.

Statement tags and declaration spans
------------------------------------

``flint tag`` displays a letter beside each statement, with blank markers
for continuation lines and intervening comments. Like the other native
commands it defaults to all branches; select a configuration when comparing
against ``flint-py tag``::

    flint tag --cpp tests/fixtures/geometry.F90
    flint tag --json -I samples/mom6/src/framework \
        -I samples/mom6/config_src/memory/dynamic_symmetric samples/mom6/src/core/MOM.F90

Common tags include ``M`` (module), ``P`` (program or interface procedure),
``S`` (subroutine), ``F`` (function), ``T`` (derived type), ``I`` (implicit
or interface), ``U`` (use), ``D`` (declaration), ``d`` (access or binding),
``C`` (construct boundary), ``E`` (executable), ``e`` (inside a construct)
and ``X`` (other specification or unparsed declaration). These are structural labels, not
compiler diagnostics.

Use ``tag --json`` for statement recognition without building expression
trees. ``kind`` distinguishes statements that share a letter, including
``allocate``, ``nullify``, ``read``, ``open``, ``goto`` and ``sync-all``.
Standalone specifications such as ``dimension`` have their own kinds;
``integer, dimension(4) :: a`` remains a ``declaration``. Assignment takes
precedence over keyword spelling, so ``read(i) = 3`` is an ``assignment``.

Single-line ``if-stmt``, ``where-stmt`` and ``forall-stmt`` records
also give the ``action`` kind and its first one-based semantic
``action_token``. For example, ``if (ready) deallocate(a)`` has action
``deallocate``. The corresponding construct openers are ``if``, ``where``
and ``forall``. Loop and selection constructs retain ``do`` and ``select``
across their different forms. Legacy ``arithmetic-if`` has three branch
labels instead of an action. ``block-data`` and ``end-block-data`` are
recognized as statement boundaries; they do not add a project unit.

In native code, ``statement%kind`` and the result of ``action_kind``
are now integers. For example, replace ``item%kind == 'if-stmt'`` with
``item%kind == stmt_if_stmt``. Import ``stmt_if_stmt``, ``stmt_call``
and ``stmt_label`` from ``flint_statements``. ``item%action`` remains
the token index (zero if absent), and ``item%action_kind == stmt_call``
identifies an embedded CALL. ``stmt_label(item%kind)`` gives the JSON
spelling. Persist labels across releases; the numbers are internal.
Unit names, outline labels and the one-letter statement tags are unchanged.
The sparse ``unit%kind`` and linked ``unit_model%kind`` use the same
codes as their opening statements. For example, compare a module's kind
with ``stmt_module``. The synthetic external group uses ``stmt_external``.
The outline inquiry ``node%kind()`` still returns a character label.

``other`` means no specific statement kind was assigned. Recognition
does not validate operands or guarantee expression coverage. For example,
an ``open`` statement can be recognized even when its control list is
unsupported by ``--expressions``.

JSON output contains one record per indexed statement. ``statement`` and
``line`` are one-based within each file. ``scope`` points to the enclosing
unit, interface, type or ``block`` opening statement, or zero outside those scopes.
For a main program without a header, ``scope`` is the negative of its first
statement number. That record carries ``implicit_program`` with the
``closing`` statement number. It retains its own tag, kind and span, even
when it opens another scope (such as an interface) with its own ``closing``.
An opening statement's ``closing`` points to its end when known.
When an enclosing construct differs from the scope, ``construct`` points
to its opening statement. For example, a statement inside an ``if`` in a
subroutine names the ``if`` as its construct and the subroutine as its
scope. A ``block`` introduces both. Branches and closing statements refer
to the corresponding opener.
``span`` is a zero-based half-open byte range into the original file.
For declarations, ``type`` and ``attributes`` are ranges, and each entry
in ``entities`` has a ``name``, a range covering its entire declarator,
and an optional ``initialization`` range including ``=`` or ``=>``.
Nested selectors, shapes and initializers are balanced, not type-checked.

Configured ``tag``, ``docs check`` and ``docs generate`` analyze a second token
stream with object and named-parameter function macros expanded. Definitions
are case-sensitive and apply at the invocation site, including definitions
from nested headers. Calls can span continuations and contain nested
arguments, strings and array constructors. Expansion is bounded and
recursive references are left unexpanded.

For example, given::

    #define SZI_(G) G%isd:G%ied
    #define DECL(x) real :: x(SZI_(grid))
    DECL(h)

``flint tag --cpp --json`` reports a declaration of ``h``. On statements
with substitutions, ``expansions`` lists each outer invocation's original
``span`` and the resulting ``tokens`` in order. Here they spell
``real :: h(grid%isd:grid%ied)``. Both the type and entity ranges point
to ``DECL(h)``. Generated ranges can overlap and are not individual edit
targets. An empty expansion has an empty token list; a statement that
vanishes keeps its original statement number and has kind ``empty``.

The original lexemes, inactive branches and gaps remain the source of
truth for display and formatting edits. ``index`` and ``outline`` use
logical tokens before macro expansion. In the semantic view, a name split
as ``VA&`` and ``&L`` does not invoke a macro named ``VAL``. Object macros
on the individual fragments can contribute to a continued identifier.

Template macros and included statements
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``--cpp-mode`` enables preprocessing and selects how Flint joins names
in source macro replacements. Plain ``--cpp`` retains the ``default``
behavior: adjacent tokens stay separate and ``##`` is unsupported.
Native callers set ``config%enabled=.true.`` and ``config%cpp_mode``
on the analysis options. No compiler macros are predefined.

* ``traditional`` handles the GNU Fortran idiom below. After expanding
  the nested call, Flint joins its result with the adjacent identifier.
  A space between ``)`` and ``b`` prevents the join. The resulting
  spelling is not rescanned as another macro::

      #define ID(a) a
      #define CAT(a,b) ID(a)b
      #define T Int
      integer :: CAT(field,T)

* ``paste`` handles explicit ``##`` between identifier fragments or
  decimal digits. An argument touching ``##`` contributes its original
  tokens. A wrapper expands the argument first. The pasted token is
  rescanned for macro names::

      #define RAW(a,b) a ## b
      #define CAT(a,b) RAW(a,b)
      #define T Int
      integer :: RAW(field,T), CAT(field,T)

The first example declares ``fieldInt``; the second declares ``fieldT``
and ``fieldInt``. Generated names retain their invocation as origin.
Flint treats spelling-sensitive invocations as opaque for editing.

``tag --expanded`` shows the active statements in include order, including
resolved headers outside the project. This is useful when a driver
contains only directives. For example, from a checkout of the
`Fortran Template Library <https://github.com/SCM-NV/ftl>`_::

    flint tag --expanded --cpp-mode=traditional -D__GFORTRAN__ -Isrc instantiations/ftlDynArrayInt.F90
    flint tag --expanded --cpp-mode=paste -Isrc instantiations/ftlDynArrayInt.F90

Both show ``module ftlDynArrayIntModule`` at its template line.
``--json`` reports ``driver``, origin ``path`` and ``line``, composed
``statement`` number, ``kind`` and ``tokens``. ``-L`` filters origin
lines. Output is a token listing; spacing is for display. Use ordinary
``tag --json`` for primary invocation spans.

Language editions and feature reports
-------------------------------------

``flint tag --list-features`` lists the tracked features and their
history. ``flint tag --std=f2018 file.f90`` lists disallowed uses.
Add ``--features`` to include permitted uses, or ``--json`` for one
record per occurrence. ``--enable-feature`` and ``--disable-feature``
override individual permissions. Add ``--strict`` to exit 1 for
disallowed uses. See `language profiles <grammar.rst>`_
for coverage, sources and the native API. This report is separate from
the expression and dependency modes.

Grammar inquiries
-----------------

``tag --grammar`` emits JSON lines with additional source structure.
For example::

    build/flint tag --grammar tests/fixtures/demo.f90
    build/flint tag --grammar --types -L 4 tests/fixtures/demo.f90

``grammar.parts`` uses inclusive semantic token indices. ``scope_parts``
uses inclusive statement numbers. If a headerless main starts with another
scope, ``implicit_program_parts`` describes the main. Declaration entities
may include ``shape``. Combine with ``--expressions`` to see ``requires``
on supported operands, or ``--types`` for a comparison with inferred
facts. The report is observational; a conflict does not change exit status.
See `grammar inquiries <grammar.rst#statement-forms-and-scope-parts>`_
for the meaning of completeness, ambiguity and rule numbers.

Expression regions
------------------

Use ``tag --expressions`` to see where expressions occur in a statement.
For example, line 4 of the bundled program contains an ``if`` condition
and a single output item::

    $ flint tag --expressions tests/fixtures/demo.f90
    tests/fixtures/demo.f90:3: rhs: 2
    tests/fixtures/demo.f90:4: condition: x .gt. 1
    tests/fixtures/demo.f90:4: output: AREA ( x , 3 )
    tests/fixtures/demo.f90:5: output: 'continued area'

Each line shows the statement's starting line, the expression's role
and its semantic tokens separated by spaces. Nested groups stay together:
``AREA(x, 3)`` is one output item. This step leaves operator grouping,
name resolution and the distinction between a call and a subscript to
later analysis.

Supported roles include:

* ``initializer`` in a declaration and ``parameter`` in a separate
  ``PARAMETER`` statement. Both exclude the leading assignment operator.
* ``kind``, ``length``, ``lower_bound`` and ``upper_bound`` in declarations.
  An omitted bound, ``*`` or assumed rank ``..`` contributes no expression.
* ``rhs`` in assignments and ``selector`` for expressions in parentheses
  on the left, including section endpoints and strides.
* ``cosubscript``, ``stat``, ``team``, ``team_number`` and ``notify``
  for image selector operands on the left of assignments. Use ``--access``
  for the full `coindexed designator <grammar.rst#designators-and-image-selectors>`_.
* ``association`` for each selector in an ASSOCIATE header. The region
  begins after ``=>``. JSON includes the original ``associate_name``
  and its semantic token number, ``associate_token``.
* ``condition`` in IF, ELSE IF, block WHERE and DO WHILE, and
  ``loop_start``, ``loop_end`` and ``loop_step`` in counted DO loops,
  DO CONCURRENT and FORALL. Concurrent headers may also have ``kind``
  and ``mask`` expressions.
* ``type_source`` in TYPEOF and CLASSOF, ``stop_code`` and ``quiet``
  in STOP and ERROR STOP, ``goto_index`` in computed GO TO, and
  ``return_code`` in RETURN with an alternate return selector.
* ``argument`` in CALL statements, excluding keyword labels, and
  ``input`` and ``output`` in I/O lists. Implied DOs expose their
  objects, ``loop_variable``, limits and optional step. ``implied_index``
  identifies the loop variable token. DATA regions also carry a
  ``data_set`` number; ``data_object``, ``data_repeat`` and ``data_value``
  distinguish the two sides of the slash delimiters.
* ``bind_name`` in BIND(C), ``type_parameter`` in parameterized derived
  types, ``rank`` in RANK guards and ``select_source`` or ``association``
  in SELECT TYPE and SELECT RANK.

Plain ``tag --json`` includes ``header`` on supported program and
procedure headers and ``format`` on FORMAT statements. Check each
record's ``complete`` flag. See `FORMAT descriptors <grammar.rst#format-descriptors>`_
for the character-to-token mapping and
`program and procedure headers <grammar.rst#program-and-procedure-headers>`_
for ambiguous statement functions.

For coverage and locations, combine the options::

    flint tag --expressions --json --cpp tests/fixtures/geometry.F90

Each statement retains its usual JSON fields and adds ``expressions``
and ``expression_coverage``. Coverage is ``complete`` when all top-level
slots are accounted for, including known statements with no expressions.
``partial`` means some regions were found but others may be missing, as
with an unrecognized I/O keyword. ``unsupported`` means the statement
could not be covered. Text output lists only the regions found. Coverage
does not establish that the expressions are valid Fortran.

Each region has a ``role``, a ``tokens`` array of spellings and inclusive,
one-based ``first`` and ``last`` token indices in the file's semantic
view. Its ``span`` covers the original bytes, including any intervening
continuations. Multiple regions produced by one macro invocation can have
the same byte range. Use the token indices to distinguish them; the byte
range alone does not identify an edit target.

The frontend routine ``expression_regions:collect_regions(view,s,item,result)``
takes the semantic view, statement number and corresponding classified
``statement``. Reuse one ``region_list`` per worker. Only
``result%items(:result%count)`` is populated; the array may be unallocated
when the count is zero. Collecting regions is optional and leaves the
source index unchanged.

Native ``expression_region%role`` and ``occurrence%role`` are integer
codes. Compare them with named constants from ``flint_roles``. Use
``role_label`` to obtain the text used in the CLI and JSON reports::

    use flint_roles, only: role_rhs, role_label
    use flint_semantics, only: region_list
    type(region_list) :: regions
    integer :: i

    call idx%regions(s, regions)
    do i = 1, regions%count
        associate (region => regions%items(i))
            if (region%role /= role_rhs) cycle
            print *, trim(role_label(region%role)), region%tokens%first, region%tokens%last
        end associate
    end do

For example, replace ``region%role == 'rhs'`` with
``region%role == role_rhs``. Store the label when persisting a role
across releases. ``role_none`` denotes an unset record; populated
regions have roles in ``1:role_count``. Statement grammar parts have
their own separate textual roles.

Statement accesses
~~~~~~~~~~~~~~~~~~

``tag --access`` adds direct uses of names to the typed tree. For example::

    flint tag --access --compact tests/fixtures/demo.f90
    flint tag --access --json tests/imports

In this mode an assignment has a complete ``lhs`` designator instead of
separate selector regions. In ``a(i) = b(i) + c%value``, ``a`` is a
``write``, both uses of ``i`` and the array ``b`` are ``read``, ``c`` is
the ``base`` and ``value`` is the component read. A ``callee`` region
records the target of CALL even when there are no arguments.

``call`` marks a CALL target or a recognized function reference.
``argument`` records passing an actual argument; the callee might read
or define it. ``unknown`` includes ambiguous array/function references.
Pointer assignment distinguishes ``pointer`` from ``target``. Allocation
and deallocation have their own access labels; bounds are expressions,
and STAT and ERRMSG are potential writes. SELECT CASE ranges have separate
lower and upper regions. READ input variables are writes, WRITE output
items are reads, and a unit may be an internal file.

In JSON, each name node carries ``access`` and a byte ``span``. Identify
an occurrence by its file and semantic ``token`` in this view. When
known, ``declaration_token`` identifies a local declaration in the same
file. ``project_object`` is a pair of integers (unit, object slot) for
joining uses across a single project run, including USE renames.
``module_parameter`` gives the qualified name of an intrinsic module
constant, for example ``iso_fortran_env::output_unit``. Such a constant
has no source declaration token or project object.
``project_function`` identifies a resolved function in that link.
These numbers can change on the next run. An included declaration may
have no primary-file token.

With ``--access --json``, each declared entity also has its own ``token``
and, when available, ``project_object``. ``shape_tokens`` is the inclusive
semantic token range of the parenthesized shape. Several entities can
share a DIMENSION range. Match this range to the lower and upper bound
regions, even if several bounds came from one macro expansion.

For coarrays, ``coshape_tokens`` and ``corank`` describe the declared
codimensions. Statement-level ``coshapes`` retain deferred colons,
explicit limits and the final star. ``lower_cobound`` and
``upper_cobound`` are separate expression roles. For example::

    flint tag --access --json -L 32:33 samples/integration_tests/coarrays_102.f90
    flint tag --dependencies --json samples/integration_tests/coarrays_34.f90

``image_token`` on a name points to the opening bracket of its image
selector. ``image_control_token`` identifies a recognized control site,
and ``all_images_token`` records the star in ``sync images(*)``.
LOCK, EVENT and NOTIFY WAIT variables have access ``update``.
STAT, ERRMSG, ACQUIRED_LOCK and the team variable in FORM TEAM are
writes. See `coshapes and image control <grammar.rst#coshapes-and-image-control>`_
for the native inquiries and limitations.

Access labels describe expression occurrences. They do not establish
execution order, aliasing, transitive effects or independence. Check
statement coverage and each region's parse status before interpreting
the absence of an access. READ destinations, DATA objects, NEWUNIT,
IOLENGTH and INQUIRE result variables are writes. WAIT reads its ID;
asynchronous READ and WRITE produce it. Declaration names and indirect
procedure effects are outside this first pass.

Direct dependencies and unresolved accesses
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Two summary modes use the same analysis without printing trees::

    flint tag --dependencies tests/fixtures/demo.f90
    flint tag --dependencies --json tests/imports
    flint tag --unresolved -L 4 tests/fixtures/demo.f90

``--dependencies`` reports the names used by each statement. For an
ordinary assignment, ``a(i) = b(j) + x`` gives ``a <- selector:i value:b
selector:j value:x`` when both arrays are known. JSON ``accesses`` retain
the spelling, role, token, source span and available declaration links.
``dependencies`` links each named input occurrence (``from``) to the
destination token (``to``). An IF or WHERE condition is a guard; a base
identifies the object containing a component. Calls and arguments remain
distinct from value reads. A ``project_subroutine`` identifies a linked
specific CALL target. Other statements, including pointer assignments,
report their accesses without fabricating a single destination.

``previous_write`` (``@#N`` in text) is the statement number of an earlier
explicit write to the same local declaration in a straight-line run of
simple scalar assignments. For ``x=x+1`` the read sees the preceding
write. Labels, calls, incomplete coverage, array and component accesses,
and changes of control flow break the run. Line selection preserves
earlier write numbers. These are lexical links; they do not model aliases,
hidden effects, branch joins or dependencies between loop iterations.

``--unresolved`` filters the summary to names with a ``reason``:
``missing_binding`` (no declaration identity), ``ambiguous_reference``
(for example, a function or subscript), ``call_target`` (no known
target), ``argument_effect`` (the argument's read/write effect is
unknown), or ``unknown_access`` (for example, a possible internal file).
It also reports partial or unsupported statement coverage and
``parse_incomplete`` when a region could not be parsed. An empty
``accesses`` list in such a record indicates a coverage gap. This query
does not diagnose invalid Fortran or filter on unknown result types.

Expression trees
----------------

``tag --tree`` implies ``--expressions``. It shows each statement containing
regions once, followed by a tree for each region. For example::

    $ flint tag --tree -L 4 tests/fixtures/demo.f90
    tests/fixtures/demo.f90:4: if (x.gt.1) print *, AREA(x, 3)
      condition
      └── gt
          ├── x
          └── 1
      output
      └── reference
          ├── AREA
          ├── x
          └── 3

Use ``-L N`` or ``--lines N:M`` with any ``tag`` mode to select whole
statements touching a physical line or inclusive range in each file.
``N-M`` also works. Selecting a continuation line includes the statement
from its starting line. Statements sharing a line are shown separately.
The source shown runs from the first token to the last, before macro
expansion. Bindings and JSON indices still refer to the full file.

Use ``--ascii`` for plain branches or ``--compact`` for one line per
expression. Very deep trees switch to compact notation after 64 levels::

    $ flint tag --tree --compact tests/fixtures/demo.f90
    tests/fixtures/demo.f90:3: rhs: 2
    tests/fixtures/demo.f90:4: condition: gt(x, 1)
    tests/fixtures/demo.f90:4: output: reference(AREA, x, 3)
    tests/fixtures/demo.f90:5: output: 'continued area'

``group`` records explicit parentheses. ``a+b*c`` gives
``add(a, mul(b, c))`` and ``a+(b*c)`` gives ``add(a, group(mul(b, c)))``.
The argument in ``call update((x))`` is ``group(x)``. See the
`expression grammar <expression-grammar.rst>`_ for more examples.

Fortran 2023 conditional expressions retain every alternative in order.
``(a ? x : b ? y : z)`` gives ``conditional(a, x, b, y, z)``. In a
conditional argument such as ``call sub((a ? x : .NIL.))``, the tree
prints ``.NIL.`` as written. JSON uses an ``absent`` node for that arm.
``--types`` compares the value arms without evaluating the conditions.

The experimental ``--tree --json`` output adds ``parse`` to each region.
``complete`` means the reader consumed the entire region. It does not
check types or establish that the program conforms to the standard.
``unsupported`` and ``depth_limit`` keep the region tokens and omit the
tree. Statement coverage is independent of these results. Coarray image
selectors and substrings of character literals are examples of syntax
outside the current reader.

On success, ``tree.root`` and each node's ordered ``children`` are
one-based indices into that tree's ``nodes`` array. Each node has a
``kind``, inclusive ``first`` and ``last`` semantic token indices, and a
``token`` identifying its operator, delimiter or leading token. Subtract
the region's ``first`` from ``token`` to index its spellings from zero.
For example, both ``.EQ.`` and ``==`` produce ``eq`` nodes.

The first child of a ``reference`` is the base; remaining children are
list items. A ``component`` node lists the parts of a ``%`` chain in order.
For example, ``CS%h_u(I,j,k)`` gives ``component(CS, reference(h_u, I, j, k))``.
The three subscripts are siblings. The CLI uses same-scope declarations to annotate some
references with ``binding`` values ``data`` or ``procedure``. Others
remain ``unresolved`` in untyped trees, including component references. Triplet children
have a ``slot`` of ``lower``, ``upper`` or ``stride``; omitted bounds
have no child.

Native callers now use ``call idx%bind(s, tree, bindings)`` and read
``bindings(i)%kind`` in place of ``tree%nodes(i)%binding``. Declare
``type(reference_binding), allocatable :: bindings(:)`` using
``reference_binding`` from ``flint_semantics``. The combined
``idx%expression`` call also fills this array with ``types=.false.``.
The JSON representation still places the binding on the reference node.

Expression types
----------------

``tag --types`` implies ``--tree``. For example::

    $ flint tag --types -L 4 tests/fixtures/demo.f90
    tests/fixtures/demo.f90:4: if (x.gt.1) print *, AREA(x, 3)
      condition
      └── gt : logical
          ├── x : integer
          └── 1 : integer
      output
      └── reference : unknown
          ├── AREA : unknown
          ├── x : integer
          └── 3 : integer

The experimental pass follows parsed declarations in the file and
enclosing scopes, including locally defined derived types. It propagates
category, kind and rank through common intrinsic operators, sections and
array constructors. Supply the same CPP options used to build the file
when macros contribute to declarations.

For a directory or multiple files, ``tag --types`` also looks up imported
objects in the selected sources. A single file uses local declarations.
Compare the same line with and without the module providing the array::

    flint tag --types -L 4 tests/imports/client.f90
    flint tag --types -L 4 tests/imports

The client imports ``temp => temperature``. With the provider selected,
``temp`` is a rank-one ``real(wp)`` array, ``temp(2)`` is a scalar data
reference and ``temp(2) + 1`` is scalar ``real(wp)``. The kind selector
comes from the provider. Line selection limits output; it does not
restrict which declarations are available. ``-I`` supplies include
paths, not modules. Select the module source explicitly or include its
directory. An explicit import hides a host variable of the same name
even if the provider is missing.

An unrestricted ``use provider`` can also hide an intrinsic. When Flint
cannot inspect the provider, it leaves implicit intrinsic references
unresolved. This includes wildcard re-exports. Select the provider's
source to enable project lookup. An explicit ``intrinsic`` declaration
or a rename excluding the original spelling can disambiguate a call.
Standard modules such as ``iso_c_binding`` are assumed intrinsic when
no project definition is found and ``non_intrinsic`` is absent.

Flint recognizes the integer named constants in ``iso_fortran_env``
and ``iso_c_binding`` (Fortran 2023 sections 16.10.2 and 18.2.2).
For example, save this as ``units.f90``::

    program units
        use, intrinsic :: iso_fortran_env, only: out => output_unit, integer_kinds
        use iso_c_binding, only: c_double, c_null_char
        write(out, *) integer_kinds, c_double, c_null_char
    end program

Run ``build/flint tag --access --json units.f90``. The name ``out``
refers to ``iso_fortran_env::output_unit``. Both ``out`` and ``c_double``
are scalar default integers. ``integer_kinds`` is a rank-one default
integer array. The character constants in table 18.1, including
``c_null_char``, are scalar characters; their kind depends on whether
the processor supports ``c_char``. Values and array sizes stay symbolic.
This support does not cover C pointer constants, derived types, module
procedures or the IEEE modules.

Direct imports work in a single file. Select a directory or multiple
files to follow re-exports. ``use, intrinsic`` always selects the
intrinsic module, even with a same-named module in the project.
``use, non_intrinsic`` requires a project provider. A function prefix
selector follows the procedure body's USE and IMPORT rules.

With the defining module selected, ``--types`` also follows data
components through imported types. For example, in ``g%box%values(2)``,
Flint looks up ``box`` in the declared type of ``g``, then looks up
``values`` in the type of ``box``. An integer subscript selects a scalar
from a rank-one array; ``values(:)`` retains rank one. A missing or
inaccessible member stays unknown even if a local variable has the same
name. A renamed type keeps its local spelling in the displayed declaration.

``tag --types`` uses the same `project include rules <#included-procedures>`_
as navigation. A declaration included inside a subroutine is local to
that subroutine. For example, if the module declares ``integer :: x``
and the subroutine includes ``real :: x``, ``x+1`` is real there. A
sibling subroutine can still see the module integer. Only statements
from the selected file are printed. Token numbers and byte ranges remain
relative to that file; an associate name declared in an include has no
``associate_token`` in the primary file.

In ``associate (x => a, y => x)``, both selectors see the enclosing
scope. Inside the body, ``x`` takes its type from ``a`` and ``y`` from
the outer ``x``. Even an unknown selector hides the outer name.
``--types`` marks uses with ``[associate]``; in JSON the name node's
``associate_token`` points to the name in the header. Selecting only
the body with ``-L`` preserves these links.

``real`` means default real; ``real(wp)`` preserves a simple kind selector
without evaluating it. ``real(?)`` means the kind is unknown. ``rank=1``
denotes a vector, ``rank=?`` an unknown rank. Scalars omit the rank.
``unknown`` means the category could not be established.
Two parameters called ``wp`` in different local scopes can have different
values. For example, adding a host ``real(wp)`` variable to
``real(1,wp)`` inside a block that redeclares ``wp`` gives ``real(?)``.

``--types`` recognizes the intrinsic inquiries ``present``, ``associated``
and ``allocated``. Their references report ``reference[intrinsic] : logical``
(scalar default logical), even when the argument type is unknown. JSON
uses ``"binding":"intrinsic"`` on the reference. The binding identifies
the generic independently of the result. For example, ``null()`` reports
``reference[intrinsic] : unknown`` because the pointer characteristics
depend on context. In ``real, pointer :: p => null()``, ``p`` still
has its declared type and ``associated(p)`` returns scalar logical.
The result belongs to the call; the procedure name itself has no data
type. Flint checks argument count and keywords for result inference
but does not validate argument attributes.

``num_images`` and ``image_index`` return scalar default integers.
``lcobound`` and ``ucobound`` return integer vectors, or scalars with
DIM, and preserve a simple KIND selector. ``this_image()`` returns a
scalar. ``this_image(coarray=a)`` returns a vector unless DIM is present.
When a positional argument could be TEAM or COARRAY, rank can be unknown.

For ``trim``, the scalar character result preserves the string's kind.
``size`` returns a scalar integer even with DIM. An explicit KIND such
as ``size(a,kind=ik)`` gives ``integer(ik)``; a compound selector gives
``integer(?)``. ``min`` and ``max`` accept integer, real or character
arguments of a common category. Scalar arguments can accompany arrays:
``max(0.0_wp,a(:,1))`` has rank one for a rank-two real array ``a``.
The result kind is retained only when the argument kinds agree.

``abs``, ``sqrt``, ``real`` and ``int`` are elemental: they preserve
the input rank. For a complex array ``z``, ``sqrt(z)`` is complex,
while ``abs(z)`` and ``real(z)`` are real with the component kind.
For integer or real input, ``real`` uses default real unless KIND is
specified. ``int`` likewise defaults to default integer. Explicit KIND
arguments follow the same rules as ``size``. A BOZ literal such as
``z'ff'`` has no intrinsic category; ``int(z'ff')`` is scalar integer.

``any(mask)`` returns a scalar of the mask's logical kind.
``any(mask,dim=1)`` reduces the rank by one. If the mask rank is
unknown, the latter result has unknown rank.

For a directly resolved function, ``--types`` reports
``reference[procedure]`` and reads the result from the type prefix or
the declaration of the result variable. This works with ``result(out)``
and with the function's own name as the result. For example::

    function make(n) result(out)
      integer :: n
      real(wp) :: out(n,n)
    end function

``make(3)`` has rank two. For an elemental function the declared scalar
result takes the rank of the array arguments. A single file can resolve
contained functions; select the defining modules as well to follow USE
association, including renames and re-exports. The procedure name node
itself has no data type. This pass does not validate argument conformance.

Type inference does not check conformance or resolve inherited components, dynamic
dispatch, generic calls, indirect calls, other intrinsic calls, implicit
typing or all forms of shadowing. SELECT TYPE
and SELECT RANK associate names hide outer declarations and intrinsics,
but their guards do not yet refine types or ranks.

With ``--json``, typed nodes carry a ``type`` object with ``category``
and optional ``kind``, derived type ``name`` and integer ``rank`` (zero
for scalar). Unknown kind and rank are omitted. The ``binding`` field
can additionally identify an imported array or component reference as ``data``.

In ``[i, (i**2, i=1,n)]``, only the second ``i`` in the values is marked
``[index]``. Its ``index_token`` and the control's ``index_token`` both
identify the semantic token introducing that index. An ``implied_do``
reports the element type of its sequence. The enclosing ``array`` has
rank one. See the `grammar survey <expression-grammar.rst#grammar-survey>`_
for scope rules and limits.

Native documentation
--------------------

Run ``flint docs`` to see the documentation commands. The original
``check-docs`` and ``gendoc`` spellings still work in scripts.

``docs check`` and ``docs generate`` select active branches by default. They use
the same statement and declaration parser as ``tag``, extract per-file
documentation in parallel, then check or link the results in source order.
Set ``OMP_NUM_THREADS`` to control parallelism or use ``docs generate -j N``.
The include search checks selected source directories after explicit
``-I`` / ``--include`` paths. ``docs generate`` also checks header-only directories.
Repeat ``--exclude PATH`` to omit files or directory trees from discovery.
For example, from the repository root::

    flint docs check --strict --arguments tests/fixtures/
    flint docs generate tests/fixtures/ -o reference/
    flint docs generate samples/mom6/src -o reference/mom6 \
        -I samples/mom6/config_src/memory/dynamic_symmetric \
        --exclude samples/mom6/src/parameterizations/CVmix \
        --index index.rst --index-title "MOM6 API" --link-format html \
        --reports build/doc-reports -j 6

``docs check`` reports missing descriptions with physical file and line
locations, including declarations in active headers. It recognizes ``!>``,
``!<``, ``!!`` and declaration groups delimited by ``!>@{`` and ``!>@}``.
It checks concrete types, components, generic interfaces and module data
except private parameters. ``--strict`` additionally checks unit headers,
abstract types, private parameters and procedure bindings. ``--arguments``
checks dummy arguments independently. Repeat ``--defer-include FILE`` to
omit findings from specific included headers in relaxed mode. Strict mode
still checks them. Exit statuses are 0 for no omissions,
1 for missing documentation and 2 for input or processing errors.

``docs generate`` writes reStructuredText pages named after lowercase module
names, with a separate ``External.rst`` for standalone program units.
It creates the output directory, replacing the pages it generates. Reference
resolution uses lexical scope, visibility, imports, renames and re-exports.
Calls with and without parentheses are recognized. Lookup checks user
procedures before discarding intrinsic names. An unavailable module in an
unrestricted ``use`` does not prevent lookup in other modules.
This is structural analysis: it does not perform generic overload selection,
full macro expansion or compiler validation. Header declarations are
examined separately without adding their tokens to the searchable source.

``--index FILE.rst`` adds a sorted module listing in the output directory.
``--index-title`` defaults to ``API reference``. ``--link-format html``
targets HTML pages and anchors from reST and graph sources. The output
pages are still reStructuredText. Unresolved calls are reported on stderr.
``--reports DIR`` writes ``parse.log``, ``excluded-dependencies.txt``,
``external.txt`` and ``unresolved.txt``. Calls imported explicitly from
unindexed modules are reported as external rather than unresolved.

``--markup`` selects how to read documentation comments:

* ``plain`` (default) escapes prose and preserves paragraphs.
* ``rst`` preserves reStructuredText blocks and relative indentation.
* ``doxygen`` translates a subset of Doxygen, including equations, sections,
  references, citations, parameter descriptions, literal blocks and tables.
  Unsupported commands produce an error. The document renderer resolves
  reference and citation roles.

Call graph sources
~~~~~~~~~~~~~~~~~~

Export Graphviz DOT or D2 alongside the pages, then render selected diagrams
in the documentation build. Flint requires neither renderer::

    flint docs generate src/ -o reference/ --call-graphs dot
    flint docs generate src/ -o reference/ --call-graphs d2 --graph-depth 2

For a public ``run`` procedure in module ``demo``, for example::

    dot -Tsvg reference/callees-flint-demo-1run.dot -o callees.svg
    d2 reference/callers-flint-demo-1run.d2 callers.svg

``callees-`` follows outgoing calls and ``callers-`` follows incoming calls.
Arrows always point from caller to callee. The default depth is one hop;
zero disables export. Empty diagrams are omitted. Private and internal
procedures can appear as neighbors; ``--include-private`` also generates
their own diagrams. Generic interfaces remain distinct nodes. Unresolved
calls are omitted. Use a fresh output directory to avoid stale diagrams.

With the Python package and the MOM6 sample installed, run
``make mom6-docs`` to compare all three markup modes, HTML links,
index, reports and DOT files byte for byte and verify relaxed and strict
argument diagnostics.

Remaining differences from flint-py
------------------------------------

All Python commands have native counterparts. This table tracks
remaining CLI differences separately from source-analysis limitations.

.. list-table::
   :header-rows: 1

   * - Area
     - Missing behavior or different interface
   * - Graph rendering
     - ``--call-graphs svg`` and ``--graph-fontsize``. Native Flint exports
       DOT or D2 for a separate renderer.

Native formatter
----------------

``flint format`` requires an explicit file or directory. It reports violations
without writing by default. Preview the combined edits before applying them::

    flint format --list-rules
    flint format --explain operator-spacing
    flint format src/
    flint format --only assignment-spacing,operator-spacing --diff src/
    flint format --only assignment-spacing,operator-spacing,callable-comma-spacing --diff --write src/
    flint format --config project.toml --exclude vendor src/

The editable rules are ``assignment-spacing``, ``operator-spacing`` and
``callable-comma-spacing``. Repeat ``--only`` and ``--skip`` or pass
comma-separated names. Existing alignment spaces are normally preserved.
``--strict`` requests exact spacing, ``--do-controls`` compacts loop
controls, and ``--exclude-function NAME`` skips comma spacing for a
callable. The latter can be repeated. Comma spacing and real addition
checks share project bindings. For multiple files the formatter builds
summaries and saves the original bytes and include probes before editing.
It reconstructs token views from that snapshot and prepares spacing edits
and semantic diagnostics with up to six workers, subject to
``OMP_NUM_THREADS``. Workers retain diagnostic locations and values;
the renderer reads excerpts from the original bytes in input order.
Patches and writes also follow input order. Each replacement checks that the
file still matches its captured bytes. This is a per-file check: the
project is not locked, and earlier writes are not rolled back.
Include the defining modules in the input to distinguish imported arrays
from functions, including renamed imports. A type-only declaration can
name an external function defined elsewhere in the input. Missing modules
and incomplete scopes can still require local heuristics. In bindings-only
mode the linker skips incomplete summaries (``project_file%complete`` is
false) and marks imports from duplicate module providers as ambiguous.
Unrelated modules still participate in lookup. Documentation generation
requires a complete project with unique module names.

By default all branches are checked. Use ``--cpp`` or ``-D``, ``-U``,
``-I`` to restrict semantic checks and spacing edits to active code.
With preprocessing enabled, comma spacing uses expanded declarations
and scopes even when run alone. For example, if ``GRID(a)`` expands to
``real :: a(2,2)``, ``a(1,2)`` is an array reference. Edits target only
gaps between tokens in the original source. Spacing skips invocations
whose expansion uses quoted macro bodies or stringification, including
forwarded arguments. ``tag --cpp --json`` marks these expansions with
``"opaque":true``; their tokens are approximate. Without preprocessing,
it conservatively protects
argument lists of locally defined macros and nested groups in files
with unread includes. The formatter preserves comments, line
endings and unrelated bytes. ``--write`` replaces changed files individually
and requires owned, writable regular files without symbolic or hard links.
Exit status is 1 for diagnostic findings (even with ``--write``) or unapplied
spacing changes, 0 for success, or 2 for errors.

With ``--diff``, stdout contains only patches. Diagnostics go to stderr,
including when there are no edits.

``--diff`` and ``--write`` skip all spacing edits on a physical line if
they would increase its code length past 132 characters, even when only
spacing rules are selected. With ``line-length`` enabled, the same guard
applies to the 512-character limit including comments. Flint reports the
skipped line, applies safe edits elsewhere and returns status 1.

``indentation`` checks block structure and physical continuation lines.
``real-addition-parentheses`` reports three or more ungrouped terms when
the expression is known to be real. It uses local, host and imported
declarations, derived-type components and selected numeric intrinsics.
It also uses explicit numeric function prefixes and typed EXTERNAL
declarations when the corresponding reference is resolved.
Unresolved operands do not establish a real sum. Both checks use semantic
tokens when preprocessing is enabled. Neither rewrites source.

Five more diagnostic rules check physical lines, including inactive
branches, before any edits. ``trailing-whitespace`` marks trailing blanks,
``mixed-indentation`` flags tabs and spaces in the same indent, and
``statement-tabs`` flags tabs between tokens. ``statement-length`` checks
code over 132 characters excluding trailing comments and whitespace.
``line-length`` checks lines over 512 characters including comments.
Both count Unicode characters rather than UTF-8 bytes.

The nearest ``flint.toml`` in the working directory or its ancestors supplies
defaults. ``--config FILE`` selects a single file instead. For example::

    [format]
    exclude = ["vendor"]

    [format.indentation]
    width = 2
    module-contents = false

    [format.assignment-spacing]
    strict = true
    do-controls = false

    [format.callable-comma-spacing]
    excluded-functions = ["max", "min"]

Omitting ``format.rules`` selects all rules; ``rules = []`` selects none.
``--only`` replaces that list and ``--skip`` removes rules. ``--strict`` or
``--no-strict`` overrides per-rule settings, and ``--do-controls`` or
``--no-do-controls`` overrides the loop policy. CLI exclusions replace their
respective configured lists. Configured paths are relative to the file,
CLI paths to the working directory. The native reader supports TOML 1.0
syntax for the formatting schema, including quoted and dotted keys,
inline tables, multiline strings, Unicode escapes and decimal, binary,
octal or hexadecimal widths. Unknown settings, duplicate definitions
and invalid values are rejected before edits. See the
`format configuration example <../python/docs/guide.rst>`_ for continuation widths.

By default searches cover all conditional branches. To select a build
configuration, use ``--cpp`` or supply ``-D``, ``-U`` or ``-I`` before
the file names::

    flint find print -DDEBUG tests/fixtures/geometry.F90
    flint index -I samples/mom6/src/framework \
        -I samples/mom6/config_src/memory/dynamic_symmetric samples/mom6/src/

The standalone Fortran preprocessor marks inactive source and preserves
original line and byte positions. It handles nested conditional groups,
``defined``, ``#elifdef``, ``#elifndef``, ``#define``, ``#undef``,
backslash-continued directives and nested includes. Quoted includes
search the including directory first;
angle includes search only the supplied directories. Header definitions
affect subsequent conditions, but header text and macro expansions are
not injected into search results.

In ``#if`` and ``#elif``, object and function macros expand as tokens at
the point of use. For example, ``#define N 1+2`` makes ``N*3`` evaluate
to 7. Empty object flags count as one; undefined names and uninvoked
function macros count as zero. Recursion is suppressed and expansion
is bounded. Expressions support decimal, octal, binary and hexadecimal
integers, arithmetic and bitwise operators, short-circuit ``&&`` and
``||``, and ``?:``. Arithmetic uses signed 64-bit integers even with
``U`` or ``L`` suffixes. This is not a full C preprocessor: variadic
macros, stringification and token pasting are not supported in conditions.

Locations are one-based lines and byte columns. The
scanner table in ``states.inc`` ships with the Fortran sources. After
changing the Python grammar, regenerate it from the repository root::

    python tools/generate_states.py

Lossless source and liminals
-----------------------------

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

``load_string(path,bytes,ok)`` accepts an in-memory source with a path
for source form and include lookup. Both loaders accept optional
``config`` of type ``options``. The default is raw source. Configured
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

The native index retains the complete lexeme stream by default. Inspect
the zero-based, half-open byte spans and kinds directly::

    build/flint --cpp --lexemes tests/fixtures/geometry.F90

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

Python interface
----------------

For the local MOM6 checkout used in the `performance comparison
<performance.rst>`_, run ``make mom6``. This
checks the corpus size, configured statement and unit counts, and Python
parity. It also checks the median configured index time against 100 ms
after warmup. Override ``MAX_MS`` or ``OMP_NUM_THREADS`` (default 6) for
other machines. For different MOM6 revisions use ``project.py --verify``
as shown below, without the fixed counts or timing budget.

Run from the checkout on Linux with Python and an OpenMP Fortran compiler::

    export OMP_NUM_THREADS=6
    python tools/bulk.py samples/mom6/src --check
    python tools/project.py samples/mom6/src \
        -I samples/mom6/config_src/memory/dynamic_symmetric --verify
    make check-integration
    PYTHONPATH=tools python

In the shell::

    from fast import Project
    p = Project("samples/mom6/src", ["samples/mom6/config_src/memory/dynamic_symmetric"])
    unit = next(u for u in p.units if u.name.lower() == "initialize_mom")
    hits = list(p.names("MOM_debugging_init", role="call", within=unit))
    print(hits[0].scope)
    print("".join(p.diff(hits, "new_name")))
    decl = next(p.names("param_file", role="declaration", within=unit))
    print(decl.entity.type_tokens)
    print(decl.source.statement(decl.statement).kind)
    refs = list(p.references(decl))
    print([(r.line, r.scope) for r in refs[:3]])
    print("".join(p.rename_diff(decl, "input_params")))
    print([(lx.kind, lx.spelling) for lx in decl.tail])
    assert ''.join(map(str, decl.source.lexemes)).encode() == decl.source.data

``references`` starts at a declared variable, excludes the declaration,
and follows host association and direct explicit USE items, including
aliases. ``rename_diff`` includes the declaration and preserves aliases.
It checks for obvious local declaration and import conflicts. These
previews are partial: wildcard imports, re-exports, caller keyword labels,
implicit declarations, and macro-generated references are not resolved.
Interface bodies, derived type definitions, BLOCK, ASSOCIATE and SELECT
TYPE/RANK regions are skipped where recognized. Review the resulting diff.

The first Project builds a temporary shared library. The benchmark times
fresh indexing, including file reads, after compilation and warmup. Each
index owns a snapshot; rebuild it after changes. The scanner benchmark
alone uses preloaded buffers.

Native corpus comparison
------------------------

Run ``make benchmark-corpus`` with local checkouts at ``samples/mom6``,
``samples/lapack``, ``samples/integration_tests`` (LFortran) and
``samples/stdlib``. To select corpora or reuse generated sources::

    make benchmark-corpus CORPUS_FLAGS="--corpus mom6 --corpus lapack --runs 5"
    make benchmark-corpus CORPUS_FLAGS="--corpus stdlib --stdlib /path/to/generated/stdlib"

By default the script copies stdlib inputs to a temporary directory
and runs its rank-4 generator with the selected Python interpreter.
This requires the generator's Python dependencies including Fypp and
joblib. ``--stdlib`` expects an existing tree with generated ``temp``
directories under ``src``. Generation is outside the timed runs.

The first pass counts expression regions and unsupported or depth-limited
trees in ``tag --tree --json``. Compact output can span several lines
when a token contains a newline. Missing regions and unrecognized
statements are outside this count. The remaining runs measure median elapsed time for
``tag --tree --compact`` with output discarded, and median peak resident
memory where ``wait4`` is available. Use ``--runs 0`` for counts alone.

For semantic coverage, run the same inputs through ``tag --types --json``::

    python tools/corpus.py --semantic --corpus flint --corpus mom6
    python tools/corpus.py --semantic --stdlib /path/to/generated/stdlib > coverage.jsonl

This mode skips timing and emits one JSON object per corpus. By default
it includes Flint's ``src`` and surveys stdlib source, tests and examples
as three separate projects. ``files`` counts paths with emitted statements.
``statements`` counts region extraction outcomes, ``regions`` counts parse
outcomes and ``categories`` counts parsed expression roots. ``references``
includes nested reference nodes; ``unknown_references`` counts only
reference roots with unknown category, grouped by reported binding.
``missing_rank`` and ``missing_kind`` count omitted fields by category;
the kind count excludes unknown and derived categories.

The ``top_`` lists show up to ten case-folded spellings per group.
``top_containing_unresolved`` counts each spelling once per unknown
root, including nested references. Different spellings can overlap.
``examples`` gives the first path and statement line for each parse
failure role and unknown root shape. Generated paths are relative to
the stdlib root. See the `semantic review <semantic-review.rst>`_ for
the baseline and interpretation.

The native pass records source byte spans, statement boundaries, name
hashes, candidate declarations and explicit program unit boundaries.
Python evaluates CPP directives and expands macros when a statement is
requested. Verification compares visible statement text, token values,
kinds and line numbers to the normal Lexer. It also checks that the
candidate filter covers every declaration recognized by Flint.

The index expects UTF-8 and single-line directives in
the main sources. It indexes physical spellings, excluding hidden header
statements and expansion-only tokens. Split identifiers can appear as
separate fragments. Unit ranges are structural approximations, including
interface bodies. Plain ``names`` matching includes nested units and does
not resolve host association, shadowing, component types or imports.
Diff previews operate on selected occurrences and never write files.
