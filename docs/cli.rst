Flint native CLI reference
==========================

For a walkthrough using the bundled Fortran files, start with the
`quick example <../README.rst#try-it-on-the-included-example>`_.
Run ``flint COMMAND --help`` for the options and exit statuses of a command.

* `Installation <#standalone-fortran-cli>`_ and `tab completion <#tab-completion>`_.
* `Finding names <#finding-names>`_, `outlines <#reading-an-outline>`_
  and `project statistics <#project-statistics>`_.
* `Project navigation <#project-navigation>`_ and `macro inventory <#macro-inventory>`_.
* `Compilation dependencies <#compilation-dependencies>`_.
* `Module coupling <#module-coupling>`_.
* `Procedure complexity <#procedure-complexity>`_.
* `Control-flow graphs <#control-flow-graphs>`_.
* `Expression inspection <#expression-inspection>`_.
* `Symbols, imports, procedures and effects <#semantic-reports>`_.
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

See the `Fortran frontend guide <frontend.rst>`_ for the native API,
`MOM6 index checker <frontend.rst#example-mom6-index-case>`_ and
`low-level source analysis <frontend.rst#low-level-source-analysis>`_.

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

Locate declarations and inspect the symbols visible at a source position::

    flint definition readings::daily_mean tests/corpus/stations
    flint definition report::mean tests/corpus/stations
    flint inspect readings::station::temperature --json tests/corpus/stations
    flint references tests/corpus/stations/report.f90:9:16 tests/corpus/stations

The first two queries resolve to the same function through a USE rename.
Give a unique name, a scope chain separated by ``::``, or a file, line and
byte column (both one-based). Include the file in the input project.
``inspect`` shows the declaration line, preceding comment block and known
rank, shape, lower bounds, positive corank and integer constant value.
JSON records also include the written type and attributes for data.

``references`` reports individual bound tokens, including explicit
imports, with their local spellings, scopes and original locations.
It omits the declaration itself. ``definition`` in the JSON output is
the qualified provider name. The search follows host and USE association,
including re-exports, and simple declared component chains. Subscripted
receivers, indirect calls, implicit names, generic dispatch and missing
dependencies can leave sites unresolved. The site labels identify syntax,
not a complete read/write analysis. Use ``find`` for spelling matches.
Supply additional source trees with ``--dependency``. The queries return
0 for a resolved target, 1 for a missing definition and 2 for errors or
ambiguous names.

Renaming a symbol
~~~~~~~~~~~~~~~~~

Select the provider or one of its references. Include all providers and
clients in the input paths. Start with a report, then review the patch::

    flint rename report::mean mean_reading tests/corpus/stations
    flint rename report::mean mean_reading --diff tests/corpus/stations
    flint rename report::mean mean_reading --write tests/corpus/stations

This edits ``daily_mean`` in its defining module and on the right of
``mean => daily_mean``. The local name ``mean`` stays unchanged. Names
in comments, strings and unrelated scopes retain their original bytes.
The replacement spelling is used exactly as given.

Rename supports explicit variables, parameters, functions and subroutines
in free-form sources. It refuses dummy arguments, components, preprocessing,
includes, fixed form, some context-dependent uses, unresolved occurrences
of the old name and any existing identifier matching the new name anywhere
in the selected project. Changed files must fit the 132-byte line limit.
Use ordinary input paths for all sources; ``--dependency`` is unavailable.

Flint links the proposed sources again and checks the set of edited token
positions before writing. Only ``--write`` changes files. Each replacement
checks the original bytes, but a later I/O failure can leave earlier
files changed. Review the diff and rebuild and test all clients, including
any outside the selected paths.

Call and type trees
~~~~~~~~~~~~~~~~~~~

Give Flint the directory containing both the definitions and the code
that uses them. For example, from the top of a `MOM6 checkout
<tracing-a-call.rst>`_::

    flint calls remapping_core_h src/
    flint callers remapping_core_h --depth 2 src/
    flint hierarchy remapping_core_h --depth 2 src/
    flint extends Recon1d --depth 7 src/ALE/
    flint uses VarMix_CS src/
    flint uses MOM_error_handler::MOM_error src/

``hierarchy`` prints the incoming and outgoing trees from a single
project build. ``--depth`` applies to both trees; JSON records include
``direction`` (``callers`` or ``calls``) and a root for each direction.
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

    flint calls m::step --cpp src/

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
the including file's directory, then the ``-I`` directories and finally
the selected directory trees. It reads the included Fortran without
expanding CPP macros inside it.

Expression inspection
---------------------

Point ``explain`` at an expression token using a one-based line and
byte column. Include the file and its providers in the input paths::

    flint explain tests/corpus/stations/report.f90:8:48 tests/corpus/stations
    flint explain tests/corpus/stations/report.f90:9:16 --json tests/corpus/stations
    flint explain tests/corpus/stations/readings.f90:13:29 --whole tests/corpus/stations

The first query selects ``+``. The left operand is a four-element real
array constructor and the right operand is a scalar integer expression.
The result takes its kind from the real operand and keeps the array's
shape, ``[4]``. The second query selects ``mean(site)`` through the
local name ``mean`` and locates its function in ``readings.f90``.

Select a literal or variable to inspect just that operand. Selecting the
name of a function or subscripted array includes its arguments or
subscripts. ``--whole`` expands the selection to the expression region,
such as the right side of an assignment. Separate call arguments have
their own regions. A statement may also report an assignment check or a
requirement on the enclosing region, such as a scalar logical condition.
These checks describe the surrounding code even when you select a
smaller operand. A conflict or unknown result is an inspection result.

``--json`` emits one object. ``nodes`` starts with the selected result,
followed by its operands. ``root``, ``id`` and ``parent`` identify nodes
within this response. Each ``span`` is a zero-based, half-open byte range
in the input file. ``expression`` shows up to 48 space-separated semantic
tokens. A declaration location identifies the declaring name or the
start of a procedure header. Source locations can point into included
files or providers supplied with ``--dependency``.

``kind`` is the selector spelling or its origin (for example ``default``).
``kind_value`` is supplied when the processor model resolves it. The
default model is ``gfortran``; use ``--processor standard`` for portable
assumptions, or use the same ``--processor-file`` and default-kind options
as ``tag``. ``shape`` lists extents in dimension order: ``[]`` is scalar,
``[null,3]`` has an unknown first extent and ``null`` means unknown rank.
Unknown categories are labeled ``unknown``. Syntax nodes such as section
triplets and procedure names need not have a separate value type.

Status 0 means Flint found a parsed expression, 1 means no supported
expression at the position, and 2 indicates an invalid query or project
error. Query positions refer to selected primary files. For declarations
use ``inspect``; for all expressions in a file use ``tag --types``.

Semantic reports
----------------

Follow a calculation through the bundled station project::

    flint symbols tests/corpus/stations
    flint imports tests/corpus/stations
    flint procedures tests/corpus/stations
    flint effects tests/corpus/stations

``symbols`` lists named scopes and explicit declarators. For example,
``readings::station::temperature`` is a real component of rank one.
The report includes written declaration attributes, known rank and
positive corank. Implicit names and imported names have no declarator
of their own. A missing rank means the inquiry did not establish it.

``imports`` shows ``USE`` and host ``IMPORT`` statements. In ``report``,
``mean => daily_mean (project)`` identifies the local spelling, the
remote spelling and the result of looking up the local name in scope.
Wildcard imports list only written renames. Generic designators such
as ``operator(+)`` have unknown resolution. A missing provider can leave
a name unavailable. To link a provider without reporting its own statements::

    flint imports --dependency tests/corpus/stations/readings.f90 tests/corpus/stations/report.f90

To review unused imports, run::

    flint imports --unused src/
    build/flint imports --unused --json --openmp -I build src/

``--unused`` lists individual names in ``USE, ONLY`` lists with no
matching local spelling in the enclosing scope or its contained scopes.
For ``mean => daily_mean`` it looks for ``mean``. It checks declarations,
literal kind parameters and included code as well as executable statements.
Comments, string contents and names following ``%`` do not count.
JSON records give the location of the local name, its scope, the module,
the remote spelling and the resolution status. No findings means empty
output. Findings do not change the exit status.

This is an advisory check. It skips wildcard associations, generic
designators, public module imports and imports at module or submodule
scope with known descendant submodules. A shadowing declaration or a
matching keyword can hide an unused name. Missing includes, unselected
submodules and inactive preprocessor branches can hide real uses.
Review other build configurations before removing an import.

``procedures`` shows that ``daily_mean(site)`` is a pure real function
with the explicit result ``average``. It also lists subroutines, separate
module procedure bodies and entries. Interface bodies are marked.
Arguments and prefixes describe the written header; an implementation
can inherit its signature from a separate interface.

``procedures --unused`` lists public module functions and subroutines
with no known consumers in the selected sources. Compare the library
and executable with the same sources plus their native tests::

    build/flint procedures --unused --openmp -I build src/
    build/flint procedures --unused --openmp -I build src/ tests/*.f90

For example, ``flint_flow::overlap`` has a consumer in ``tests/effects.f90``.
The first command can flag it for review; the second sees that consumer.
Use ``--dependency PATH`` to include callers without reporting their
own procedures. ``--json`` adds ``"public":true`` and ``"unused":true``
to each matching procedure record. Findings leave the exit status unchanged.

The check resolves names in their declaring scopes. Explicit imports
(including renames), local calls, generic specifics, binding targets and
callback references can all count as consumers. A procedure's own
recursive call does not count. Interface bodies, separate module procedure
bodies, internal procedures and ``BIND(C)`` entry points are excluded.
Matching names can conceal unused procedures. External clients,
unresolved references and other build configurations may also account
for a finding. Review the public API before changing visibility.

To check individual dummy arguments, run::

    flint procedures --unused-arguments src/
    flint procedures --unused-arguments --json src/

Each finding identifies a dummy in a function or subroutine definition.
The location points to the argument in the header. JSON includes the
qualified procedure ``scope``, argument ``name``, one-based ``position``
and ``intent`` when known. Use this option separately from ``--unused``.

The check counts reads, writes, specification expressions and references
from contained procedures. Listing a dummy in a declaration or attribute
statement does not by itself count. Interface bodies, alternate return
slots and inherited argument lists are skipped. The check uses names
and scope information; matching keywords can hide an unused argument,
and missing includes or inactive branches can hide a reference.

Review each finding before changing a signature. An overriding procedure
can require a dummy to match its interface. ``INTENT(OUT)`` can have an
effect on entry even with an empty body: Flint's ``clear_analysis`` uses
it to release allocated components and restore defaults.

``effects`` reports operations by statement. For example, the call to
``compare_neighbor`` undefines ``delta`` on entry through an ``INTENT(OUT)``
dummy. ``define? delta [body]`` marks a possible definition inferred from
the interface. ``gaps: body`` means the inquiry has not established the
body's effects. A guard indicates conditional execution. Event order
does not establish evaluation order, and absence of events cannot prove
purity or reachability. Text omits non-executable statements with only
a generic statement gap and no events.

All four commands accept ``--json`` for one object per line. Records
identify the primary file, line, column, statement number, named scope
and kind. Included declarations can inform analysis without appearing
as separate primary records. Import items carry local and remote names
for ``USE``, with ``incomplete`` set when the lookup has gaps. Effect
records include ``events`` and ``gaps`` arrays, retaining generic gaps.
Event names identify subject tokens, not complete storage paths. Token
and guard indices refer to the composed semantic view.

By default the reports inspect all branches. To analyze Flint itself
with OpenMP lines and generated headers after building, for example::

    build/flint imports --json --openmp -I build src/

Control-flow graphs
-------------------

``flint cfg NAME`` shows which statements can execute next within one
procedure or main program. To inspect Flint itself after building::

    build/flint cfg syntax::classify --openmp -I build src/
    build/flint cfg syntax::classify --json --openmp -I build src/
    build/flint cfg syntax::classify --dot --openmp -I build src/ | dot -Tsvg -o classify.svg

Names are case-insensitive. Use the qualified name printed by
``flint complexity`` (for example ``module::host::inner``) to select an
internal procedure, or quote ``'<main>'`` for a headerless main program.
An unqualified name must be unique. No matching definition returns
status 1; ambiguous names and input errors return status 2. Flint selects
active CPP branches and expands includes. It needs no external module
definitions to build the graph.

A basic block groups consecutive actions with a single path through them.
For ``if (x < 0) return``, the test has a ``true`` edge to the return
action and a ``false`` edge to the next statement. The return action
leads to the procedure exit. These two actions share a source statement.
Unreachable blocks remain visible.

* ``IF`` arms join at ``END IF``. ``SELECT CASE``, ``SELECT TYPE`` and
  ``SELECT RANK`` dispatch to guards, with a no-match path if needed.
* Controlled loops have body and done paths. A bare ``DO`` has no
  implicit done path. Loop-back and ``CYCLE`` edges return to the loop
  header; ``EXIT`` leaves its target construct. A loop header represents
  iteration control as a whole, including any increment and test.
* ``RETURN`` and termination statements lead to the synthetic exit with
  distinct edge labels. Flint follows numeric and computed jumps,
  arithmetic ``IF``, alternate returns and explicit I/O label transfers.
  An assigned ``GO TO`` or missing target leads to an ``unresolved``
  block. This block marks uncertainty, not normal completion.

``--json`` produces one object with ``name``, ``path``, ``line``,
``blocks`` and ``edges``. Each block has an integer ``id``, a ``kind``
(``entry``, ``block``, ``exit`` or ``unresolved``), ``reachable`` and
``statements``.
Each action records its one-based ``statement`` number in the composed
source, ``kind``, physical ``path`` and ``line``, and space-separated
token ``text``. Edges have ``from`` and ``to`` block IDs and a ``kind``.

This is a structural graph. It does not evaluate conditions, follow
calls into other procedures, or model expression-level decisions,
implicit termination or parallel scheduling. ``WHERE`` masks and
``FORALL`` operate within the scalar path. Use ``flint effects`` for
information about masked accesses. A path in the graph may be infeasible.

Dominators and post-dominators
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

Use ``--dominators`` to see which blocks a path must pass through::

    build/flint cfg syntax::classify --dominators --openmp -I build src/

Consider a branch where both alternatives continue to the same statement::

    B1  entry
          |
    B2  if (x < 0) then
        /       \
    B3 y=-x    B4 y=x
        \       /
    B5  print *, y
          |
    B6  exit

Every path from entry to B5 goes through B2. B2 is the closest such
block before B5, its **immediate dominator** (``idom``). In the other
direction, every path from B2 to exit passes through B5. B5 is the
**immediate post-dominator** (``ipdom``) of B2. Neither B3 nor B4 is
required. Adding a ``return`` in B3 would let execution bypass the print.

The table shows block IDs and the first action of each block. Follow
successive ``idom`` links to find all earlier dominators. ``--dot``
annotates blocks while preserving control-flow edges. ``--json`` adds
``idom`` and ``ipdom`` to each block and ``dominance_complete`` to the
graph. A dash in text or ``null`` in JSON means no parent is available.

Entry has no immediate dominator. Exit has no immediate post-dominator.
Unreachable blocks have neither. Post-dominance considers only paths
that reach the synthetic exit, including ``STOP`` and ``RETURN``. A
block with no exit path has no post-dominator. If a reachable transfer
has an unknown target, Flint withholds both trees, warns on stderr and
sets ``dominance_complete`` to ``false``.

Natural loops
~~~~~~~~~~~~~

Use ``--loops`` to see which blocks can repeat in a procedure::

    build/flint cfg syntax::classify --loops --openmp -I build src/
    build/flint cfg syntax::classify --loops --json --openmp -I build src/

A natural loop has one entry block, its **header**. A **back edge**
returns to the header from a block that the header dominates. The block
at the start of that edge is a **latch**. For example::

    do i = 1, n
      if (a(i) < 0) cycle
      a(i) = sqrt(a(i))
    end do

Both ``cycle`` and the normal end of the iteration return to the same
header. Flint groups them into one loop with two latches. A branch to a
block that can only leave the loop counts as an exit at the branch.
For example, with ``if (bad) return``, the true edge leaves the loop
before the return itself executes.

Flint uses reachable paths in the graph. This also finds loops built
with ``GO TO``. A ``DO`` whose body always returns before the next
iteration has no reachable back edge. The analysis does not calculate
trip counts or prove iterations independent.

``--loops --dot`` highlights headers in light blue, back edges in blue
and exits in orange. ``--loops --json`` adds a ``loops`` array and an
``irreducible`` flag to the graph. Each loop records:

* ``header``, ``path`` and ``line``: the entry block ID and its first action.
* ``depth`` and ``parent``: outermost loops have depth one and a null
  parent. A nested loop names its enclosing loop's header block ID.
* ``blocks`` and ``latches``: member block IDs (including nested loops)
  and the distinct blocks with edges back to the header.
* ``exits``: edges from members to nonmembers, using the graph's
  ``from``, ``to`` and ``kind`` fields.

If cycles remain after removing the back edges, the graph contains
multiple-entry flow. Flint reports the natural loops it found and sets
``irreducible`` to ``true``. A reachable unresolved transfer prevents
dominance analysis, so both ``loops`` and ``irreducible`` are ``null``.
An empty array means the analysis ran and found no natural loops.
Combine ``--loops`` with ``--dominators`` to inspect both results.

Reaching definitions
~~~~~~~~~~~~~~~~~~~~

``flint cfg NAME --reaching`` asks which assignments could supply each
direct scalar read. For example, save this as ``sum.f90``::

    subroutine run(n, y)
      integer n, y, i, x
      x = 0
      if (n > 5) x = 1
      do i = 1, n
        x = x + i
      end do
      y = x
    end

Run ``flint cfg run --reaching sum.f90``. The row ``6  x <- 3, 4, 6``
means that the first iteration can read either initial assignment.
Later iterations can read the value written by line 6 itself. Line 8
also has three possible sources because the graph allows zero iterations.
The analysis follows structural paths without solving the conditions.

With multiple source files, ``--reaching`` links declarations before
analyzing the selected procedure. For example, if ``types.f90`` defines
the type of ``b`` in ``run.f90``, use
``flint cfg run --reaching types.f90 run.f90``. Knowing that ``b%items``
is an array can reveal a read of ``k`` in ``b%items(k)``. A single source
file is analyzed on its own. Missing modules can leave effects unresolved,
and a known procedure interface alone does not establish all call effects.

``entry`` means a path reaches procedure entry without a tracked
assignment. Arguments, saved values and declaration initializers can
already supply a value there. This is **not** an uninitialized-variable
diagnostic. ``[unknown]`` means the list may be incomplete. For example,
an unresolved call may change a variable. A subsequent definite scalar
assignment replaces the old value, so uncertainty about earlier writes
need not affect later reads.

For ``if (n < 0) return``, uncertainty about procedure cleanup belongs
to the return. It does not affect the read of ``n`` or the path that
continues past the test. A function call inside the test itself can
still make that path uncertain.

For a resolved pure procedure, Flint can sometimes exclude writes even
when it has no body summary. For example, suppose ``bump`` is a pure
subroutine taking an integer with ``intent(inout)``::

    x = 1
    t = 2
    call bump(t)
    y = x + t

If ``x`` is an independent local integer, its value still comes from
``x = 1``. The source of ``t`` remains uncertain. This check requires a
validated standalone call with simple scalar arguments. Pure functions
with validated arguments and intrinsic results can also preserve earlier
definitions. Flint still flags missing reads: a pure procedure can read
host or module state. An ordinary impure call with the same argument
intents can change other objects.

The analysis uses statement effects in the expanded source file.
Possible IEEE state changes alone do not invalidate scalar definitions.
It tracks scalar reads by declaration (including known intrinsic
argument reads), ordinary assignments
and counted loop variables. Consider a write to an array::

    subroutine fill(a, y)
      integer a(2), y, x
      x = 7
      a(1) = x
      y = x
    end

Both reads of ``x`` trace to line 3. Flint can establish that ``x`` is a
local scalar with storage independent of ``a``. It can make the same
distinction for direct writes to array sections and derived-type
components. The write still appears in ``barriers`` because Flint does
not track the values of individual elements or components. Use each
read's ``unknown`` flag to see whether its sources are uncertain.

The same reasoning applies to allocation. For example::

    subroutine resize(y)
      integer, allocatable :: work(:)
      integer n, y
      n = 4
      allocate(work(n))
      work = [1, 2]
      deallocate(work)
      y = n
    end

The assignment can implicitly resize ``work``. Neither resizing this
integer array nor explicitly allocating or freeing it changes the local
scalar ``n``. Flint checks every allocation target. A pointer, a derived
type that could run a finalizer, a ``STAT=`` write or an unresolved call
in a bound can still make a read uncertain.

Distinct dummy argument names alone do not establish independence.
Pointers, targets and allocatables are outside the scalar analysis.
Calls, unsupported writes and gaps in statement effects can make answers
uncertain even for unrelated variables. Shared storage, volatile or
asynchronous declarations can affect the entire file. A listed assignment
identifies a source site; it says nothing about the validity of the value
computed there.

Use ``--reaching --json`` for a separate report with ``name``, ``reads``
and ``barriers`` (actions with incomplete effects for this analysis).
Each read has a ``variable``, ``declaration_token`` in the expanded view,
``read`` location, ``definitions`` locations, and ``entry`` and ``unknown``
flags. Locations include ``path``, ``line`` and ``statement``. A reachable
unresolved transfer makes both arrays ``null``. Use this report separately
from ``--dot``, ``--loops``, ``--dominators`` and ``--unreachable``.

Data dependencies
~~~~~~~~~~~~~~~~~

``flint cfg NAME --data-deps`` shows possible dependencies between
actions in one procedure. Try the ``sum.f90`` example above::

    flint cfg run --data-deps sum.f90
    flint cfg run --data-deps --dot sum.f90 | dot -Tsvg -o sum.svg
    flint cfg run --data-deps --json sum.f90

For ``x = 1; y = x; x = 2``, the graph has three arrows:

* ``RAW`` (read after write): the first assignment supplies ``x`` to
  ``y = x``. Text and DOT label these arrows with the variable alone.
* ``WAR`` (write after read): ``y = x`` reads the old value before
  ``x = 2`` overwrites it.
* ``WAW`` (write after write): the two assignments to ``x`` must keep
  their order to preserve the final value.

For each tracked scalar write, Flint searches backwards on each path for the
preceding write and the reads between them. A definite write ends that
path's search. The graph orders separate actions; it does not add WAR
edges for evaluation within one assignment.

The assignment ``x = x + i`` has an arrow back to itself: a previous
iteration can supply the value of ``x``. The initial assignments can also
supply it. The test and assignment of a single-line ``IF`` have separate
action IDs even though they share a line. ``entry`` means a path reaches
the start of the procedure without a tracked definition.

The graph includes tracked reads, writes and actions with
incomplete effects. A dashed arrow in DOT or ``[unknown]`` in text means
the list of possible predecessors may be incomplete. ``[order unknown]``
marks a write whose earlier reads or writes may be missing, even when
there is no arrow to mark. An action marked ``[incomplete effects]``
can affect some reads while leaving others alone. The graph uses the same
project linking and restrictions as ``--reaching``. It omits dependencies
due to control flow and untracked storage. Missing arrows
do not establish that actions can run in parallel.

JSON ``nodes`` have an action ``id``, ``kind``, ``statement``, ``path``,
``line``, ``text``, ``barrier``, ``unknown`` (any uncertain read at
that action) and ``order_unknown``. A possible floating-point environment
effect adds ``ieee_environment: true``. Entry has ID 1 and statement 0.
Each edge gives ``from`` and ``to`` action IDs, ``kind`` (``RAW``,
``WAR`` or ``WAW``), ``variable``, ``declaration_token`` and ``unknown``.
RAW and WAR include ``read_token``. WAR and WAW include the destination
``write_token``. Tokens use the expanded
source. Repeated operands such as ``x + x`` produce separate edges.
A reachable unresolved transfer makes both arrays ``null``.

Array elements in loops
^^^^^^^^^^^^^^^^^^^^^^^

For direct accesses in the same loop nest, Flint also reports array
dependency candidates. For example::

    do i = 2, n-1
      a(i) = a(i-1)
      b(i) = b(i+1)
      c(i) = a(i)
    end do

The first assignment writes an element read one iteration later
(``RAW a distance [1]``). The second reads an element overwritten one
iteration later (``WAR b distance [1]``). The last reads the value just
written in the same iteration (``RAW a distance [0]``). In a nest,
``[0,1]`` means the same outer iteration and one inner iteration later.
Distances count iterations, including for descending loops.

Consider a counted nest with one index absent from the destination::

    do j=1,ny
      do k=1,nz
        do i=lo-1,hi
          a(i,j) = a(i,j) + b(i,j,k)
        end do
      end do
    end do

If ``lo`` is an independent local unchanged throughout the ``k`` loop,
successive ``k`` iterations can revisit the same ``a(i,j)``. Flint
reports candidate RAW and WAW edges at ``[0,1,0]``. These are marked
uncertain: one iteration is a possible separation, and other distances
can occur. A store without a matching read gives only the WAW edge.
``--vectorize`` suggests reviewing the update for a reduction. Check
the operation and numerical requirements before changing evaluation order.

Flint checks for a control-flow path between accesses. A definite write
to the same element blocks that path. For a carried dependency it checks
paths to and from the loop header. Longer distances and shifts across
outer iterations are marked uncertain because intermediate iterations
can overwrite the element. A path may still be infeasible at run time.

JSON nodes with detected array accesses add ``array_access`` and
``array_unknown``. The latter (``[array unknown]`` in text and DOT)
flags incomplete analysis, including unsupported selectors, accesses
outside loops, different nests, and comparisons without a supported
distance. Flint leaves conflicts between unordered ``DO CONCURRENT``
iterations unresolved. It does not infer independence between different
array names or track array values from procedure entry.

For an unresolved node, ``array_issues`` records the ``variable``,
occurrence ``token`` and ``cause``. Text and DOT show the occurrence
as ``name@#token``. For example, ``array-target eta@#42`` means Flint
stopped at the ``TARGET`` attribute on the declaration used by that
reference. It has not established that a pointer actually reaches
``eta``. Possible causes include:

* ``array-pointer``, ``array-target``, ``array-storage``: pointer
  indirection, a target, or unsupported storage identity or locality.
* ``array-call-argument``, ``array-effect``: effects inferred through a
  procedure interface, or other unsupported or conditional effects.
* ``array-rank``, ``array-subscript-unknown``: an access without a known
  scalar result, or a selector outside the supported element model.
* ``array-bound``, ``array-outside-loop``, ``array-different-nests``:
  a loop control expression, no enclosing loop, or incompatible nests.
* ``array-distance-unknown``, ``array-path``, ``unordered-conflict``:
  no unique distance, missing control-flow evidence or a possible
  conflict across unordered iterations.

An unsupported reference gives the first reason it was excluded.
Pair comparisons can add findings for both references. The same action
can therefore have several findings. Use ``--loop-deps`` to see which
ones affect a particular loop.

Array edges add ``distance`` and the corresponding ``indices`` in
outer-to-inner order (header order for concurrent indices), plus
``source_token`` and ``target_token`` for the two occurrences.

Loop-carried dependencies
~~~~~~~~~~~~~~~~~~~~~~~~~

Use ``flint cfg NAME --loop-deps`` to review each reachable ``DO`` in
a procedure. For example, save this as ``sweep.f90``::

    subroutine sweep(a)
      real a(100,100)
      integer i,j
      do j=1,100
        do i=2,100
          a(i,j)=a(i-1,j)
        end do
      end do
    end

Run ``flint cfg sweep --loop-deps sweep.f90``. The distance ``[0,1]``
means that the write and the later read share a column ``j`` and differ
by one iteration of ``i``. Flint lists this RAW candidate under ``i``.
Only the first nonzero coordinate carries the dependency. For scalar
edges Flint checks whether a path through the loop header connects the
two actions without another definition of that scalar. Loop counter
updates are excluded.

Each loop has one status:

* ``carried``: at least one candidate crosses iterations. The loop can
  also have unresolved effects. A scalar accumulation may be a reduction;
  a temporary may need a private copy per iteration.
* ``unknown``: no carried edge was established and some effects,
  array selections or transfers remain unresolved. In particular,
  ``unordered-conflict`` flags possible shared storage across
  ``DO CONCURRENT`` iterations without imposing an execution order.
  ``alias-unknown`` identifies unresolved storage association.
* ``none-detected``: no carried candidate or unresolved storage issue was
  found within this analysis. This does **not** prove independence,
  safe parallel execution or SIMD eligibility. The limitations of
  ``--data-deps`` still apply, including incomplete alias analysis.

Warnings can accompany any status. For example::

    do concurrent (i=1:n)
      a(i) = b(i) * factor
    end do

* ``ieee-environment``: arithmetic or an intrinsic can affect IEEE
  floating-point state. Review exception flags and trapping behavior
  before changing execution order. The warning alone does not imply
  that one iteration reads another's result.
* ``incoming-scalar``: the source of a value such as ``factor`` is
  uncertain, but Flint found no possible write to that independent
  local anywhere in this loop. This includes bounds of nested counted
  loops evaluated on each outer iteration. ``--reaching`` retains the
  uncertainty about the incoming value. A possible write inside the
  loop still requires review.
* ``read-only-alias``: a counted loop reads a pointer or ``TARGET``
  element and writes only independent local array elements and loop
  counters. For example, in ``a(i)=p(i-1)`` a pointer ``p`` cannot
  designate the ordinary local array ``a`` without ``TARGET`` or
  another means of association. Check association and input strides;
  Flint does not infer the pointer's layout. ``--data-deps`` keeps the
  original ``array-pointer`` or ``array-target`` issue. A pointer write,
  a dummy destination or an unknown call prevents this refinement.
* ``pointer-destination``: a single assignment such as
  ``d%field(i,j)=a(i,j)`` writes through a pointer. Each qualifying
  counted loop varies a subscript of the destination array. The
  nest has no other work and its inputs are constants or independent
  locals. Check the pointer's association and actual strides even
  when the first subscript varies by one. ``--data-deps`` still
  reports ``array-pointer``.
* ``private-temporary``: consider giving each iteration its own copy
  of a local scalar. For example, ``t=i+j`` followed by ``a(i,j)=t``
  resets ``t`` before reading it. Flint checks for later references
  in the procedure and retains the carried storage dependencies.
  Verify that no other code observes the final value before making
  the change.

For ``DO CONCURRENT`` with no locality clauses or only ``SHARED``,
Flint compares reads in the mask with writes in the body. For example,
``do concurrent(i=2:n, a(i)>0)`` followed by ``a(i)=0`` tests and
writes the same element within an iteration. Changing the test to
``a(i-1)>0`` introduces a possible conflict with another iteration.
Flint also tracks selected elements read by intrinsics such as ``abs``.

Flint also recognizes a single ``LOCAL`` integer used as the counter
of a counted loop that fills the concurrent body. For example::

    do concurrent (j=1:12) local(k)
      do k=1,12
        do concurrent (i=1:12)
          a(i,j) = a(i,j) + b(i,j,k)
        end do
      end do
    end do

Different ``i`` or ``j`` values select different destinations. The
``k`` loop revisits the same destination, and Flint reports
``array-unknown`` there because the subscripts give no unique distance
along ``k``. The private counter leaves the outer ``k`` unchanged.
Other ``LOCAL`` uses, ``LOCAL_INIT``, ``DEFAULT(NONE)`` and ``REDUCE``
retain a control gap.

``--loop-deps --json`` returns ``name`` and ``loops`` in source order.
Each loop has a ``header`` action ID, ``path``, ``line``, ``text``,
``status``, ``carried``, ``issues`` and ``warnings``. Each carried edge gives the
``from`` and ``to`` action IDs used by ``--data-deps``, source and target
locations, kind, variable, uncertainty and distance (``null`` for
scalars). Issues and warnings give an action ID, location and reason.
Array issues add ``variable`` and ``token``. For ``array-unknown``,
``cause`` gives the specific reason from the list above. A reachable
unresolved transfer makes ``loops`` null. Use this report separately
from ``--loops``, which describes natural cycles in the CFG.

Vectorization advice
~~~~~~~~~~~~~~~~~~~~

Use ``flint cfg NAME --vectorize`` to decide what to check in a
compiler's SIMD report. SIMD instructions can perform the same operation
on several elements at once. Consider these loops in ``sweep.f90``::

    subroutine sweep(a,b,c,n)
      integer n,i
      real a(n),b(n),c(n)
      do i=1,n
        a(i)=b(i)+c(i)
      end do
      do i=2,n
        b(i)=b(i-1)+c(i)
      end do
    end

Compare the source analysis with a compiler build::

    flint cfg sweep --vectorize sweep.f90
    flint cfg sweep --vectorize --strict-ieee sweep.f90
    gfortran -O3 -fopt-info-vec-all -c sweep.f90

Both loops advance the first subscript by one. The first receives
``check-compiler`` by default. With ``--strict-ieee`` it receives
``review-warnings`` because the addition may affect IEEE exception
flags. The second receives ``dependency`` in both modes: the read of
``b(i-1)`` can consume the preceding iteration's write, reported as
``RAW b distance [1]``. In a GNU Fortran 16.2.1 build the compiler
vectorized the first loop and missed the second. Results depend on
the target, options and compiler. Measure performance on representative
inputs. Flint neither changes the source nor invokes the compiler.

Use ``--strict-ieee`` when reviewing floating-point reproducibility.
It highlights possible IEEE effects in the overview and counts them
when assigning review priorities. The check is broad: even a real
``MAX`` can trigger it. A warning does not establish that vectorization
will change the result. Both modes retain ``ieee-environment`` evidence
in ``--detailed`` and ``--json``. Incoming scalar warnings and dependency
findings keep their usual priority. The switch does not change compiler
options or the separate ``--loop-deps`` report.

Flint checks carried updates for four reduction patterns. For example::

    do i=1,n
      total = total + x(i)*w(i)
      scale = factor(i) * scale
      lowest = min(lowest, x(i))
      highest = max(x(i), highest)
    end do

Each accumulator must be a direct operand of ``+``, ``*``, intrinsic
``MIN`` or intrinsic ``MAX``. Flint checks the expression tree and
the type and kind of the result. The same test applies to a repeated
array element such as ``a(i,j)`` inside a ``k`` loop. The accumulator
name must appear only in that update, once on each side. This excludes
running totals used to produce intermediate results and can also skip
unrelated names with the same spelling. ``total = total*w(i) + x(i)``
remains a general recurrence.

Check the initial value, other dependencies, calls and aliases before
parallelizing. A candidate retains its dependency priority. Real and
complex sums and products can change rounding and IEEE exceptions
when regrouped. For real extrema, check NaNs and signed zeros. Integer
sums and products can overflow in a different intermediate order.
These cautions appear even without ``--strict-ieee``.

The default text report counts all reachable loops, groups findings
by the next check to make and shows up to five examples per group.
Reduction counts include all selected loops, even those beyond the
five examples. Use ``--obstacles`` to see each candidate.
For larger unresolved groups it counts one representative issue per
loop, preferring an array reference when available. Examples follow
source order; their position gives no indication of execution time.
Single-line excerpts preserve spacing from the primary file. Continued
and included statements may use token spacing.

To see more of a group or inspect individual findings::

    flint cfg sweep --vectorize --candidates sweep.f90
    flint cfg sweep --vectorize --obstacles sweep.f90
    flint cfg sweep --vectorize --detailed sweep.f90
    flint cfg sweep --vectorize --obstacles --json sweep.f90

``--candidates`` lists every ``check-compiler`` and ``review-warnings``
loop. ``--obstacles`` lists every ``dependency``, ``conflict``,
``review-access`` and ``unresolved`` loop. Choose at most one filter.
``--detailed`` retains the full text evidence in source order, including
outer loops and other work when unfiltered. JSON always includes the
full evidence for the selected loops. Use ``--detailed`` with text only.

The first applicable priority determines the recommendation. All
dependency evidence remains available in detailed text and JSON:

* ``conflict``: inspect unordered accesses in ``DO CONCURRENT``.
* ``dependency``: trace carried dependencies and review any candidate
  reductions before reordering iterations.
* ``unresolved``: inspect unknown effects, aliases, bounds or control flow.
* ``no-repetition``: known bounds allow at most one iteration.
* ``outer-loop``: inspect the reachable inner loops first.
* ``inspect-work``: no tracked element write uses a loop index.
* ``review-access``: check layout and stride. No varying write axis
  has exclusively first-subscript uses with a step of 1 or -1.
* ``review-warnings``: check incoming scalar values, read-only aliases and, with
  ``--strict-ieee``, numerical assumptions before interpreting compiler remarks.
* ``check-compiler``: look for generated vectors and benchmark the loop.
  This priority gives no guarantee of safety, vectorization or speedup.

``--vectorize --json`` adds ``advisory: true`` to the loop dependency
report and ``priority``, ``recommendation``, ``contains_loop``,
``reductions`` and ``axes`` to each loop. Each reduction gives the
``variable``, ``action`` ID, ``operation`` (``sum``, ``product``,
``minimum`` or ``maximum``), ``type``, ``array_element`` flag and
``caution`` (empty for integer extrema).
Each axis gives its ``index``, signed ``step``
and ``trips`` before masking (``null`` when unknown). ``first_subscript``
and ``later_subscript`` count tracked subscript occurrences using the
index, including simple offsets. ``later_example`` names one such
array when available. ``indexed_write`` records any tracked write
using the index. For ``a(i,j)``, ``i`` varies the fastest dimension
of a contiguous Fortran array. ``j`` varies a later dimension.

The ``pattern`` is ``first-unit-step``, ``first-nonunit-step``,
``unknown-step``, ``later-dimension``, ``mixed-dimensions`` or
``untracked``. The counts cover direct non-component element accesses
accepted by dependency analysis. They cannot determine physical stride
for a noncontiguous actual argument. Alignment, vector width, run-time
alias checks and profitability remain compiler and measurement questions.

Finding unreachable code
~~~~~~~~~~~~~~~~~~~~~~~~

Scan every procedure in the selected files or restrict the report to a
single definition::

    build/flint cfg --unreachable --openmp -I build src/
    flint cfg --unreachable --json src/
    flint cfg update --unreachable src/

Flint checks the graph's entry and exit, block boundaries, edge targets
and successor types before following edges from entry. Alternate ``ENTRY``
points also start paths. Consider this example::

    subroutine update(x)
      integer x
      if (x < 0) then
        stop
        call record_error(x)
      end if
      x = x + 1
    end

The negative branch stops and the other branch skips the call. Neither
path reaches ``record_error``. The increment is reachable because there
is a path to it when ``x`` is nonnegative.

In graph JSON, ``reachable`` is ``true`` for a block visited from entry,
``false`` for a block with no path from entry, or ``null`` if an unresolved
transfer on a reachable path leaves the answer unknown. DOT highlights
unreachable blocks in pink and unknown blocks in yellow.

``--unreachable`` reports the first substantive action of each unreachable
block. It skips structural markers such as ``END IF`` and no-op
``CONTINUE`` statements. If a reachable jump has an unknown destination,
Flint warns on stderr and withholds uncertain findings for that procedure.
Findings are advisory and return status 0. With ``--json`` the result is
an array of records with ``name``, ``path``, ``line``, ``block``,
``statement`` and ``text``. Use ``--dot`` on the named procedure without
``--unreachable`` to inspect the surrounding graph.

Procedure complexity
--------------------

Use ``flint complexity`` to find procedures with many decisions. For
example, run these commands from the Flint source tree after building::

    build/flint complexity --openmp -I build src/
    build/flint complexity --json --openmp -I build src/

Flint ranks complete procedure definitions and main programs by decreasing
cyclomatic complexity, preserving input order for ties. Internal procedures
get their own scores. Interface bodies are skipped. Flint expands includes
and selects active CPP branches; imported modules need not be available.

Each score starts at one. Flint adds:

* One per block or single-line ``IF`` and each ``ELSE IF``.
* One per controlled ``DO`` (including ``WHILE`` and ``CONCURRENT``),
  ``FORALL``, ``WHERE`` or masked ``ELSEWHERE``.
* One per non-default branch of ``SELECT CASE``, ``SELECT TYPE`` or
  ``SELECT RANK``. A list such as ``CASE (1, 2, 3)`` counts once.
* Two per arithmetic ``IF`` and one per label in a computed ``GO TO``.

For example, a counted loop containing ``if (a(i)>0 .and. valid) exit``
scores three: one for entry, one for the loop and one for the test.
Logical operators, unconditional ``DO``, ``ELSE``, default branches and
unconditional transfers add nothing. This is a syntactic estimate. It
does not model reachability, I/O error paths or alternate returns.

``Nesting`` is the maximum depth of loops, selections and conditionals,
including single-statement controls. Branches share their construct's
level. ``Statements`` counts logical body statements, including declarations
and construct endings, excluding the unit header, closing statement,
interface blocks and the internal procedure section.

``--json`` returns an array with ``name`` (qualified by enclosing units),
``path``, ``line`` (one-based), ``cyclomatic``, ``nesting`` and
``statements``. A headerless main program is named ``<main>``.

Module coupling
---------------

Run ``flint coupling tests/corpus/stations`` to rank modules by the
number of direct consumers. Ties are sorted by name::

      Fan-in Fan-out  Total-in Total-out  Module or file
           1       0         1         0  network
           1       0         1         0  readings
           0       2         0         2  file:tests/corpus/stations/report.f90

``Fan-in`` counts distinct consumers. ``Fan-out`` counts distinct
dependencies. ``Total-in`` and ``Total-out`` also follow indirect links,
counting each reachable unit once. For example, if two modules both
import a third, a program using both has fan-out two and total-out three.

Each module or submodule has its own row, even when several share a file.
A ``USE`` inside a contained procedure counts toward its enclosing module.
Submodules use ``ancestor:child`` names and depend on their direct parent.
Consumers outside modules are grouped by source path under ``file:``.
These are compilation relationships; the counts say nothing about how
often a routine runs.

To analyze Flint after building, include its generated headers::

    build/flint coupling --openmp -I build src/
    build/flint coupling --json --openmp -I build src/

``--json`` emits an array of records with ``name``, ``path``, ``fan_in``,
``fan_out``, ``total_in``, ``total_out`` and the sorted direct neighbor
lists ``consumers`` and ``dependencies``. The command uses the same active
branches, include expansion and module lookup as ``dependencies``.
Only local providers count. By default, ``coupling`` assumes that a
module named in a ``USE`` statement but missing from the selection is
external. It warns once per unresolved module on stderr, naming the first
source file that imports it. The report still goes to stdout and the
command succeeds. Check these warnings for misspellings, omitted sources
or unexpected preprocessor settings.

Use ``--external NAME`` to acknowledge a known external provider and
suppress its warning. Use ``--strict`` to fail on any remaining unresolved
imports. For example::

    flint coupling --strict --external mpi --external netcdf src/

Missing headers, missing submodule parents, duplicate providers and
module cycles remain errors (exit status 2). ``flint dependencies``
always requires explicit acknowledgement of missing external providers.

Compilation dependencies
------------------------

Run ``flint dependencies`` on the files that make up one build. For example::

    flint dependencies tests/corpus/stations
    flint dependencies --json tests/corpus/stations
    flint dependencies --dot tests/corpus/stations | dot -Tsvg -o stations.svg
    flint dependencies --make tests/corpus/stations

The driver imports modules from two other files, so the last command emits
this GNU Make rule::

    report.o: network.o readings.o

Each consumer depends on the file providing a used module or the direct
parent of a submodule. Imports satisfied within the same file create no
edge. Flint also tracks nested Fortran and CPP includes. Active branches
are selected automatically; pass the build's ``-D``, ``-U``, ``-I``,
``--openmp`` and source form options. For example::

    flint dependencies --external mpi -DUSE_MPI -I include src/

Use one ``--external NAME`` per module supplied outside the selected tree.
Explicit intrinsic imports need no providers. Standard intrinsic modules
and OpenMP modules are recognized when no local provider exists, unless
the import says ``NON_INTRINSIC``. Missing providers or includes, duplicate
definitions and dependency cycles produce diagnostics on stderr and exit
status 2. An empty selection returns 1.

The default listing shows ``source: prerequisites``. DOT arrows point
from consumers to providers; dashed edges identify includes. ``--json``
returns an array with ``path``, ``provides``, ``imports``, ``dependencies``
(direct source paths) and ``includes`` (header paths) for each file.
Module names are lowercase. Submodule keys use ``ancestor:child``.
For the inputs of individual assignments use ``flint tag --dependencies``.

``--make`` assumes a flat object directory and an existing rule to compile
each source and its module files together. It omits objects without extra
prerequisites. Object basenames must be unique. Object names and include
paths must use letters, digits, underscores, periods, slashes, plus signs
or hyphens. To reproduce Flint's own fragment after a build::

    build/flint dependencies --make --build-dir build --openmp src/

``--build-dir DIR`` adds DIR to the include search and emits ``$(OUT)/``
before object names and in place of that directory on header paths.
Define ``OUT`` in the consuming Makefile. Use ``make update-dependencies``
in Flint's checkout to replace the fragment only after successful analysis.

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

See `reading the outline from Fortran <frontend.rst#native-outline-inquiries>`_
for the corresponding ``flint_source`` inquiries.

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

During directory traversal Flint indexes regular files as potential
headers, including files in directories with no Fortran sources. Quoted
CPP includes and Fortran ``INCLUDE`` first try the including file's
directory. Angle includes start with the explicit ``-I`` directories.
Both forms try ``-I`` directories in command-line order before falling
back to the index. For example::

    flint coupling src/ config_src/
    flint coupling -I config_src/memory/dynamic_symmetric src/ config_src/

If a header is unique in the selected trees, the first command finds
it automatically. If several files match, Flint lists the candidates.
The second command chooses a configuration and still discovers other
headers recursively. A request for ``group/flags.h`` must match that
whole path suffix. ``--exclude`` removes candidates from discovery.
Passing an individual file does not recursively search its neighbors.

Use ``--strict-includes`` to disable automatic discovery when reproducing
a compiler's include search. It leaves quoted local lookup and explicit
``-I`` paths in effect. This option alone does not enable preprocessing.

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

``--openmp`` activates conditional Fortran source independently of CPP.
In free form, Flint treats a leading ``!$`` followed by whitespace or a
continuation ampersand as two spaces. In fixed form, the sentinels are
``!$``, ``c$``, ``C$`` and ``*$`` in columns 1–2. The remaining columns
keep their positions. Ordinary and conditional lines can continue one
another, including inside a character literal::

    !$ integer :: n
    !$ n = 1 + &
    !$     2
    s = 'ab&
    !$&cd'

Without the option, conditional lines are comments. Use the mixed
literal example only with conditional compilation enabled. Flint leaves
``!$omp`` directives as comments in both modes. The option neither
defines ``_OPENMP`` nor enables CPP; pass ``-D_OPENMP=202111`` separately
if the selected build uses that macro value. Native callers set
``config%openmp=.true.``.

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
    flint tag --json tests/corpus/stations/report.f90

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

With CPP enabled, ``/* ... */`` is whitespace in ordinary source and
headers. A block can span lines, including lines that look like directives.
The original comment bytes and line endings remain available through
``lexemes``. Fortran strings, ``!`` comments and the ``//`` concatenation
operator retain their ordinary meaning::

    x = 1 /* intermediate
             note */ + 2
    s = '/*' // '*/'

Blocks do not nest. An unterminated block is a preprocessing error.
All three modes below use whitespace for block comments; they do not
implement traditional CPP token joining through ``/**/``.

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

    flint tag --access --json tests/corpus/stations/network.f90
    flint tag --dependencies --json tests/corpus/stations/network.f90

In this example each station publishes a daily mean. In
``difference = published[neighbor] - local``, ``neighbor`` selects the
remote image. The dependency report labels it ``selector`` and labels
``published`` and ``local`` as ``value``.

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

For example, compare these two queries::

    flint tag --unresolved --json tests/imports/client.f90
    flint tag --unresolved --json --dependency tests/imports/fields.f90 tests/imports/client.f90

The first reports ``temp`` with ``resolution: unavailable``,
``module_name: fields`` and ``remote_name: temperature``. It preserves
the ``ambiguous_reference`` reason because the USE statement alone
cannot distinguish an array from a function. The second resolves
the array and removes that finding. Both JSON summary modes also
report ``unverified`` for an import without a visible export in a
supplied module and ``ambiguous`` for competing bindings. An
``incomplete_lookup`` flag indicates missing scope or visibility evidence.
A wildcard USE alone cannot identify the origin of an unknown name.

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

JSON stores the binding on the reference node. Native callers use
`separate binding records <grammar.rst#analysis-stages>`_.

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

``tag --types --json`` adds ``argument_status`` to references to
``PRESENT``, ``ALLOCATED``, ``ASSOCIATED``, ``KIND``, ``RANK``, ``SHAPE``,
``SIZE``, ``LBOUND``, ``UBOUND``, ``ALL``, ``ANY``, ``COUNT``, ``SUM``,
``PRODUCT``, ``MAXVAL`` and ``MINVAL``, and modeled elemental mathematics
functions. For example, ``sqrt(-1.0)`` reports ``value_domain`` while
``sqrt(x)`` with a real variable has unknown argument status. Both retain
their real result. ``aimag(z)`` preserves the component kind and rank
of complex ``z``; ``conjg(z)`` also preserves the complex category.

``atan(x=z)`` accepts a complex argument. ``atan(y,x)`` requires two
conformable real arguments of the same kind, with at least one nonzero
value in each pair. ``mod(a,p)`` and ``modulo(a,p)`` check for a zero
divisor. A variable divisor generally leaves the status unknown.

``aint`` and ``anint`` retain the input real kind unless KIND is
specified. ``floor``, ``ceiling`` and ``nint`` return default or selected
integer kind. ``exponent`` always returns default integer.

For complex ``z``, ``cmplx(z,wp)`` selects kind ``wp``. With real
``x``, ``cmplx(x,wp)`` uses ``wp`` as the imaginary part and returns
default complex. ``cmplx(x,kind=wp)`` selects the kind explicitly.
Flint accepts BOZ literals in numeric conversions without interpreting
the target bit pattern.

For ``real a(3)`` and ``integer i``, ``size(a,1)`` is
``valid``, ``size(a,2)`` is ``invalid`` with ``argument_reason``
``dim_range``, and ``size(a,i)`` is ``unknown`` with reason
``dim_unknown``. All three have scalar integer results. An absent status
means the call was unchecked. To inspect calls in Flint itself::

    flint tag --types --json src/semantics/expression_types.f90 |
      jq -c '.expressions[].tree.nodes[]? | select(.argument_status)'

For a directory or multiple files, ``tag --types`` also looks up imported
objects in the selected sources. A single file without dependencies uses local declarations.
Compare the same line with and without the module providing the array::

    flint tag --types -L 4 tests/imports/client.f90
    flint tag --types -L 4 tests/imports
    flint tag --dependency tests/imports/fields.f90 -L 4 tests/imports/client.f90

The client imports ``temp => temperature``. With the provider selected,
``temp`` is a rank-one ``real(wp)`` array, ``temp(2)`` is a scalar data
reference and ``temp(2) + 1`` is scalar ``real(wp)``. The kind selector
comes from the provider. Line selection limits output; it does not
restrict which declarations are available. ``-I`` supplies include
paths, not modules. Select the module source explicitly or include its
directory. An explicit import hides a host variable of the same name
even if the provider is missing.

``--dependency PATH`` adds a Fortran source file or directory to the
linked project. Repeat the option for additional libraries or their
prerequisites. On ``tag`` it implies ``--types``. Only the primary
sources produce statements, access reports and unresolved-name reports.
Typed JSON identifies references to external objects and selected
procedures with ``dependency_path``. It names the defining source even
through a re-export. For ``CALL`` the field is on the statement; with
``--access`` or ``--dependencies`` look on the corresponding name access.
An absent field alone does not establish that a reference is local:
unresolved names have no known provider.

``calls``, ``callers``, ``uses`` and ``extends`` can follow links into
dependencies and show their source locations. For example::

    flint tag --access --json --dependency ../lib src/
    flint calls advance --dependency ../lib src/

Dependency files use the same preprocessing, source form and processor
settings as the project. Supply header search paths separately with
``-I``. ``--exclude`` applies to both groups. A dependency inside a
scanned project directory is linked once and omitted from tag output.
Naming the file explicitly as a positional input makes it a report
target. Overlapping paths and symlink aliases are compared by canonical
path. At least one project source must remain.

Supply source or an interface-only Fortran module. Dependency analysis
is source-based by design. Flint does not read compiler-specific
``.mod`` files or binary libraries. Missing dependency paths,
empty source directories and dependency files that cannot be summarized
(for example, an unclosed module) are errors. Missing modules in otherwise
readable source can still leave references unresolved. Flint does not
search installed libraries or choose between competing module definitions
by option order.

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
even when its value is known. ``real(?)`` means the kind is unknown. ``rank=1``
denotes a vector, ``rank=?`` an unknown rank. Scalars omit the rank.
``unknown`` means the category could not be established.
Two parameters called ``wp`` in different local scopes can have different
values. For example, adding a host ``real(wp)`` variable to
``real(1,wp)`` inside a block that redeclares ``wp`` gives ``real(?)``.

``tag --types`` assumes common GNU Fortran kind values by default.
Use ``--processor=standard`` to disable target assumptions. The language
edition (``--std``) is independent. ``--kind-values`` implies
``--types --json`` and adds a numeric ``kind_value`` to each type where
known, keeping the symbolic ``kind``. For example::

    flint tag --kind-values src/
    flint tag --types --processor=standard src/
    flint tag --kind-values -fdefault-integer-8 -fdefault-real-8 src/

``--processor=gfortran`` sets integer, logical and real to 4, double
precision to 8 and character to 1. ``-fdefault-integer-8`` changes
integer and logical to 8. ``-fdefault-real-8`` sets real to 8 and
double precision to 16; add ``-fdefault-double-8`` to keep double
precision at 8. Overrides apply after the profile, regardless of order.
For example, with ``integer(int32) :: n`` and ``int32`` imported from
``iso_fortran_env``, ``n-1`` has kind 4 under the GNU profile and kind
8 with ``-fdefault-integer-8``. This can change generic selection and
whether a procedure call reports ``kind_mismatch``.

The GNU profile interprets legacy numeric and logical star sizes as
bytes. For example, ``complex*16`` has two eight-byte components and
therefore ``kind_value`` 8. Standard and file profiles leave these
extensions unresolved. ``character*16`` supplies a length.

To capture a different target, compile the probe with the application's
compiler and flags and run it on the target::

    gfortran -fdefault-real-8 tools/processor_probe.f90 -o probe
    ./probe > target.toml
    flint tag --kind-values --processor-file=target.toml src/

The file replaces the profile. It accepts one lowercase key and positive
decimal value per line (``default_integer = 4``), blank lines and ``#``
comments. Missing values stay unknown. Flint never runs a compiler or
probe itself. The probe records integer decimal ranges (``integer_9 = 4``)
and binary real precision and range (``real_15_307 = 8``). Supply all
available choices in each family: Flint selects the smallest sufficient
range or precision. The Fortran 2018 probe omits logical selection.
Add entries such as ``logical_8 = 1`` and ``logical_32 = 4`` for logical
storage sizes in bits. The GNU profile assumes binary reals including
kinds 10 and 16 and logical kinds 1, 2, 4, 8 and 16. The probe also
reports C interoperability kinds, including target-dependent values
such as ``c_long``, ``c_size_t`` and ``c_intptr_t`` that the built-in
profile leaves unknown.

``--kind-values`` includes ``char_length`` for character expressions
whose element length is known. For example, ``repeat('ab',3)//'!'``
has length 7. ``adjustl(s)`` preserves the declared length of ``s``;
``trim(s)`` usually depends on its contents. Flint omits unknown lengths
and reports zero for an empty string.

``--kind-values`` distinguishes two numbers. For ``real(8) :: x``,
``kind(x)`` returns a default integer: under GNU defaults its
``kind_value`` is 4 and its ``inquiry_value`` is 8. The conversion
``real(1,kind(x))`` therefore has ``kind_value`` 8. Flint also resolves
literal arguments to ``selected_int_kind``, ``selected_real_kind``,
``selected_logical_kind`` and ``selected_char_kind`` (DEFAULT, ASCII
and ISO_10646). Only positive answers are reported. Unsupported requests,
negative failure codes and general constant expressions remain unresolved.

For character concatenation, ``path//c_null_char`` preserves the
default kind of ``path`` when the target establishes that ``c_char``
has the same value. Without that evidence the resulting kind can
remain unknown.

``--types`` recognizes the intrinsic inquiries ``present``, ``associated``
and ``allocated``. Their references report ``reference[intrinsic] : logical``
(scalar default logical), even when the argument type is unknown. JSON
uses ``"binding":"intrinsic"`` on the reference. The binding identifies
the generic independently of the result. For example, ``null()`` reports
``reference[intrinsic] : unknown`` because the pointer characteristics
depend on context. In ``real, pointer :: p => null()``, ``p`` still
has its declared type and ``associated(p)`` returns scalar logical.
The result belongs to the call; the procedure name itself has no data
type. The arguments of ``associated(p)`` can still have status
``unknown`` because the pointer declaration alone cannot establish
whether its association status is defined at the call.

``kind`` and ``rank`` return scalar default integers. ``shape`` returns
an integer vector even for a scalar source. A simple explicit KIND is
preserved symbolically. For example, ``shape(x,kind=ik)`` returns
``integer(ik) rank=1``.

``num_images`` and ``image_index`` return scalar default integers.
``lbound``, ``ubound``, ``lcobound`` and ``ucobound`` return integer vectors, or scalars with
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

``all`` and ``any`` preserve the mask's logical kind. ``count`` gives
an integer of default or specified kind. ``sum`` and ``product`` preserve
the numeric element type and kind. ``maxval`` and ``minval`` accept
integer, real and character arrays. These reductions give a scalar
without DIM and reduce the rank by one with DIM.

For ``real a(2,3)`` and ``logical m(2,3)``, ``sum(a,m)`` is scalar,
``sum(a,1,m)`` is a vector and ``sum(a,mask=m(:,1))`` reports invalid
arguments with reason ``mask_shape``. If the second argument of
``sum(a,x)`` could be either DIM or MASK, the result keeps the real
category and the rank is unknown. Use ``dim=`` or ``mask=`` to see
the result for a specific form.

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
itself has no data type.

For an explicit interface, ``tag --types --json`` reports argument
status on the function reference or on the CALL statement. With
``--access --json``, inspect the callee node for a subroutine. For
example, save the following as ``calls.f90``::

    program demo
      call put(1, last=2)
      call put(1)
      call put(1, last=2.0)
    contains
      subroutine put(first, middle, last)
        integer :: first, last
        integer, optional :: middle
      end subroutine
    end program

Inspect the three calls::

    flint tag --types --json calls.f90 |
      jq -c 'select(.kind=="call") | [.line,.argument_status,.argument_reason]'

The first call supplies both required arguments. The second reports
``association`` and the third reports ``type_mismatch``. A named generic
interface can select a unique specific by argument names, type, kind
and rank. Missing or competing evidence leaves the reference unresolved.
After selection Flint also checks simple elemental shape constraints,
pointer and allocatable requirements and some INTENT(OUT) and
INTENT(INOUT) restrictions. For example, if ``a`` has four integer
elements and ``take`` expects an explicit array of three integers,
``call take(a(2))`` supplies exactly three elements. ``call take(a(3))``
reports ``sequence_short``. General sections and symbolic bounds can
leave the available or required element count unknown.

Derived types can match by declaration identity across files and
renames, including when a constructor generic shares the type name.
Type parameters, inheritance and independently declared SEQUENCE and
BIND(C) types can require additional evidence.
For example, an actual declared ``real(rk)`` can match a ``real(wp)``
dummy if ``rk`` is a USE rename of the same ``wp`` parameter. When
Flint cannot establish the relationship, expect ``unknown`` with
``kind_unknown``. A missing status means the call was unchecked.

Type inference does not check general conformance or resolve inherited
components, dynamic dispatch, generic operators, indirect calls,
other intrinsic calls, implicit typing or all forms of shadowing.
SELECT RANK refines the selector within each literal rank guard, including
when there is no explicit associate name. RANK (*) gives a rank-one
assumed-size array and RANK DEFAULT preserves assumed rank. Symbolic
guard values remain open. SELECT TYPE uses the guarded type within
each TYPE IS or CLASS IS branch and preserves the selector's rank.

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
Both commands use `recursive include discovery <#source-selection>`_.
They also search the parent directories of individually named files
after explicit ``-I`` paths unless ``--strict-includes`` is set.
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

To include direct module relationships and links to source lines, run
from the repository root with relative input paths::

    flint docs generate src/ -o reference/ --module-links --link-format html \
        --source-url 'https://example.org/project/blob/main/{path}#L{line}'

``--module-links`` adds **Uses** and **Used by** lists for documented
modules, including imports inside their procedures. Links target RST
pages by default or HTML with ``--link-format html``. ``--source-url``
substitutes the URL-encoded input path (required ``{path}``) and optional
one-based ``{line}`` for each documented unit. Absolute input paths
will also be absolute in the generated links.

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

The token spacing rules are ``assignment-spacing``, ``operator-spacing`` and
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
``real :: a(2,2)``, ``a(1,2)`` is an array reference. Spacing edits target only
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
changes, 0 for success, or 2 for errors.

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
tokens when preprocessing is enabled. Real addition is diagnostic only.
Select ``--only indentation`` or set ``fix = true`` under
``[format.indentation]`` to preview or correct leading whitespace on
statements. Explicit ``fix = false`` retains diagnostics even with
``--only``. Comments and directives retain their indentation.
``--only continuation-indent`` applies just the continuation part of
this policy. With ``--only indentation --skip continuation-indent``
only statement starts move. Deeper continuation alignment is preserved.
Set ``indent-cases = false`` under ``[format.indentation]`` to line up
guards with SELECT, or ``flush-labels = true`` to put numeric labels in
column one. Under ``[format.continuation-indent]``, ``align-open = true``
requests the column following the first opening delimiter.

``comment-indent`` matches standalone comments to the following code.
``cpp-indent`` flushes directives left. ``ampersand-spacing`` normalizes
existing gaps before trailing markers. ``expand-tabs`` expands whitespace
tabs to tab stops (``width = 4`` by default), preserving literal content.
``procedure-blank-line`` and ``block-blank-line`` insert missing blank
lines after CONTAINS or explicit procedure endings, and after common
block endings, respectively. A selected blank-line maximum of zero takes
precedence.

Five default rules check physical lines, including inactive
branches, before any edits. ``trailing-whitespace`` marks trailing blanks,
``mixed-indentation`` flags tabs and spaces in the same indent, and
``statement-tabs`` flags tabs between tokens. ``statement-length`` checks
code over 132 characters excluding trailing comments and whitespace.
``line-length`` checks lines over 512 characters including comments.
Both count Unicode characters rather than UTF-8 bytes.

Protected program units
~~~~~~~~~~~~~~~~~~~~~~~

Keep formatting exceptions in ``flint.toml``. Exclude entire directories
or files with ``exclude``. To keep a named program unit in the analysis
while suppressing formatting diagnostics and edits, use ``protect``::

    [format]
    exclude = ["vendor", "src/generated.f90"]
    protect = ["src/model.f90:step", "src/io.f90:read_grid"]

Paths are relative to the configuration file. Names are case insensitive.
Flint protects all matching units from the first line of the header
through the last line of the matching END, including contained procedures
and inactive branches within those lines. A missing file is a configuration
error. If a selected file has no complete matching unit, Flint reports an
error and leaves that file unchanged. With preprocessing enabled the unit
header and ending must be visible in the selected configuration.
Source comments have no special formatting meaning.

Whitespace cleanup
~~~~~~~~~~~~~~~~~~

Start with a report, preview the patch, then apply the same selection::

    flint format --only trailing-whitespace,blank-lines,final-newline src/
    flint format --only trailing-whitespace,blank-lines,final-newline --diff src/
    flint format --only trailing-whitespace,blank-lines,final-newline --write src/

These native fixes work on physical lines, **including inactive CPP
branches**. They can be selected independently of token spacing. A
trailing backslash can splice lines during preprocessing, so Flint
leaves potentially affected whitespace in place and reports the finding.

* ``trailing-whitespace`` reports by default. Allow trimming with
  ``--only trailing-whitespace`` or ``fix = true`` in its table.
  Existing ``format.rules`` lists alone do not authorize trimming.
* ``blank-lines`` limits consecutive blank or whitespace-only lines.
  The default maximum is one. Comments and directives end a run.
* ``final-newline`` terminates a nonempty last line, using the preceding
  line ending or LF for single-line input. It leaves empty files alone.

The latter two rules require explicit selection. Each cleanup rule
accepts ``fix = false`` to keep findings diagnostic even with ``--only``,
``--diff`` or ``--write``. For example, to preview or apply trimming
and limit blank lines while only reporting missing final newlines::

    [format]
    rules = ["trailing-whitespace", "blank-lines", "final-newline"]

    [format.trailing-whitespace]
    fix = true

    [format.blank-lines]
    max = 2

    [format.final-newline]
    fix = false

Additional spacing rules
~~~~~~~~~~~~~~~~~~~~~~~~

Select ``declaration-spacing`` for top-level ``::``, ``pointer-spacing``
for ``=>``, ``control-spacing`` for the gap in ``if (`` and similar
controls, or ``comma-spacing`` for commas including array subscripts.
Set ``compact = true`` in the corresponding rule table to omit spaces.
``component-spacing`` (``%``), ``power-spacing`` (``**``) and
``concat-spacing`` (``//``) default to compact. Set ``compact = false``
to request spaces and ``strict = true`` for exactly one space.
The dedicated comma and pointer rules take precedence over the older
callable and operator rules. Each accepts ``fix = false`` for reports.

``parenthesis-spacing``, ``array-spacing``, ``slice-spacing`` and
``named-argument-spacing`` default to compact gaps inside parentheses,
inside array delimiters, next to section bounds and around keyword
argument equals signs. ``logical-spacing`` defaults to spaced operators.
Each supports ``compact`` and ``strict`` independently.

Column alignment
~~~~~~~~~~~~~~~~

Select ``align-declarations`` for ``::``, ``align-assignments`` for
``=`` and ``=>``, and ``align-comments`` for trailing comments. Each
rule works on consecutive single-statement lines. Blank lines, labels,
directives, continuations, standalone comments and tabs in code break
groups. Groups that would exceed the column limits are left alone.
Alignment takes precedence over exact spacing before the aligned token.
``align-attributes`` lines up first attribute commas and
``align-initializers`` lines up first declaration initializers.

Keyword case
~~~~~~~~~~~~

``keyword-case`` lowercases recognized statement keywords, including
common pairs such as ``END IF``. ``logical-case`` handles logical
constants, ``intrinsic-case`` handles intrinsic calls and
``identifier-case`` handles bound data names outside component selectors.
Each accepts ``uppercase = true`` in its own table. Include defining
modules to distinguish user functions from intrinsic calls. Flint skips
these rules under preprocessing and when it detects macro definitions
or preprocessor includes.

Line wrapping
~~~~~~~~~~~~~

``split-calls`` breaks single-line ``call`` statements after each outer
argument comma when code exceeds ``[format.split-calls]`` ``width``
(default and maximum 132). It uses the continuation indentation setting.
Already continued calls, files with CPP directives, calls with tabs or
non-ASCII code and calls that cannot fit this way are left alone.

``split-declarations`` wraps lists after ``::``. ``split-arguments``
wraps first-level comma lists on assignment right-hand sides.
``split-expressions`` breaks after top-level binary ``+``, ``-``,
``//``, ``.and.`` and ``.or.``. Set ``width`` separately for each.
All four rules preserve nested expressions and skip existing continuations.

Syntactic normalization
~~~~~~~~~~~~~~~~~~~~~~~

``compound-keywords`` expands spellings such as ``endif`` to ``end if``.
``explicit-end`` supplies the matching program unit kind and name on a
bare ``end``. ``declaration-separator`` adds ``::`` to simple intrinsic
declarations without selectors. Each is opt-in and follows the keyword
case rule's macro restrictions.

``symbolic-relations`` converts dotted comparisons such as ``.ne.`` to
symbolic operators such as ``/=``. It preserves generic operator names
and follows the same macro restrictions as ``keyword-case``.
Use ``operator-spacing`` separately to change surrounding whitespace.

Statement organization
~~~~~~~~~~~~~~~~~~~~~~

``split-statements`` replaces a single semicolon between statements
with a line break, preserving the line's leading spaces. Combine with
``indentation`` to indent each statement according to its block.
Semicolons in strings and comments are preserved. Preprocessed files
and files with CPP directives are skipped.

``sort-use`` alphabetizes runs of plain ``use name`` statements.
Blank lines, comments and qualified imports end a run. ``sort-only``
alphabetizes single-line ``use name, only:`` lists of simple names.
Both compare names case insensitively and preserve original spelling.
Renames, generic imports and files with CPP directives are skipped.
``declaration-blank-line`` separates declarations from ordinary
executable statements without reordering declarations.

Formatter configuration
~~~~~~~~~~~~~~~~~~~~~~~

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

For a project that wants two-space indentation, uppercase keywords
and wrapping at 100 columns, with import ordering reported for review::

    [format]
    rules = ["indentation", "keyword-case", "split-calls", "sort-use"]

    [format.indentation]
    width = 2
    fix = true

    [format.keyword-case]
    uppercase = true

    [format.split-calls]
    width = 100

    [format.sort-use]
    fix = false

Omitting ``format.rules`` selects the default rules; ``rules = []`` selects none.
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
backslash-continued directives and nested includes. See
`source selection <#source-selection>`_ for include search order. Header definitions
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

See `tokens, gaps and comments <frontend.rst#tokens-gaps-and-comments>`_
for direct Fortran inquiries and an example that reads documentation
comments without parsing command output.

The native index retains the complete lexeme stream by default. Inspect
the zero-based, half-open byte spans and kinds directly::

    build/flint --cpp --lexemes tests/fixtures/geometry.F90

Inactive branches remain in the lexeme stream. See the
`physical lexeme arrays <frontend.rst#physical-lexeme-arrays>`_
for the meaning of each span and the inactive flag.

Python interface
----------------

For the local MOM6 checkout used in the `performance comparison
<performance.rst>`_, run ``make mom6``. This
checks the corpus size, configured statement and unit counts, and Python
parity. It also checks the median configured index time against 100 ms
after warmup. Override ``MAX_MS`` or ``OMP_NUM_THREADS`` (default 6) for
other machines. For different MOM6 revisions use ``project.py --verify``
with the appropriate include paths, without the fixed counts or timing budget.

Try the bundled station project from the checkout on Linux with Python
and an OpenMP Fortran compiler::

    export OMP_NUM_THREADS=6
    python tools/bulk.py tests/corpus/stations --check
    python tools/project.py tests/corpus/stations --verify
    make check-integration
    PYTHONPATH=tools python

In the shell::

    from fast import Project
    p = Project("tests/corpus/stations")
    unit = next(u for u in p.units if u.name.lower() == "report")
    hits = list(p.names("compare_neighbor", role="call", within=unit))
    print(hits[0].scope)
    print("".join(p.diff(hits, "new_name")))
    decl = next(p.names("average", role="declaration", within=unit))
    print(decl.entity.type_tokens)
    print(decl.source.statement(decl.statement).kind)
    refs = list(p.references(decl))
    print([(r.line, r.scope) for r in refs[:3]])
    print("".join(p.rename_diff(decl, "daily_average")))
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

``make benchmark`` and ``make benchmark-corpus`` default to the station
project in ``tests/corpus/stations`` and Flint's ``src/``. The station
project combines a derived type, an array reduction, a renamed import
and a coarray exchange. Analyze it without a coarray runtime::

    make benchmark CORPUS_FLAGS="--corpus stations --runs 0"
    build/flint calls report tests/corpus/stations

The optional ``--review`` set uses checkouts at ``samples/mom6``,
``samples/lapack``, ``samples/integration_tests`` (LFortran) and
``samples/stdlib``. In semantic and assignment modes it also includes Flint.
Select projects or reuse generated sources with::

    make benchmark-corpus CORPUS_FLAGS="--corpus mom6 --corpus lapack --runs 5"
    make benchmark-corpus CORPUS_FLAGS="--corpus stdlib --stdlib /path/to/generated/stdlib"

For LFortran the script reads ``RUN`` entries in the integration suite's
``CMakeLists.txt`` as data. It runs free-form sources with ``--openmp``
and reports fixed-form groups separately by line length (0 means
unlimited) and explicit CPP selection. This includes fixed-form ``.f90``
files and their auxiliary sources. The free-form group leaves CPP off:
the fixtures require different definitions and preprocessor capabilities.
Experimental ``template_*`` and ``infer_walrus_*`` tests are excluded;
ordinary Fortran ``*_oracle`` counterparts of the latter remain.

When stdlib is selected, the script copies its inputs to a temporary directory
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

For assignment checks, use ``tag --assignments`` directly or summarize
the same inputs with the corpus tool::

    flint tag --assignments --dependency lib/ app/
    python tools/corpus.py --assignments --details sites.jsonl
    python tools/corpus.py --assignments --linked --corpus mom6 --corpus stdlib

The CLI emits one JSON object per assignment candidate, including
single-line actions. Each row contains ``path``, ``statement``, ``line``
and ``status``. ``invalid`` and ``unknown`` include a reason. ``valid``
means the implemented checks passed. Recognized pointer assignments
have ``"pointer":true`` and status ``unchecked``. A selected defined
assignment includes a local or project subroutine index for this analysis.
An invalid assignment does not change the command's exit status.

The corpus summary groups sites by status and reason and gives the first
example of each reason. ``pointers`` is a subset of ``unchecked``.
``--details`` saves the individual rows with their corpus names.

For semantic coverage, run the same inputs through ``tag --kind-values``::

    python tools/corpus.py --semantic --corpus flint --corpus mom6
    python tools/corpus.py --semantic --stdlib /path/to/generated/stdlib > coverage.jsonl
    python tools/corpus.py --semantic --linked --corpus mom6 --corpus stdlib

This mode skips timing and emits one JSON object per corpus. When selected,
it surveys stdlib source, tests and examples
as three separate projects. ``files`` counts paths with emitted statements.
``statements`` counts region extraction outcomes, ``regions`` counts parse
outcomes and ``categories`` counts parsed expression roots. ``references``
includes nested reference nodes; ``unknown_references`` counts only
reference roots with unknown category, grouped by reported binding.
``missing_rank``, ``missing_kind`` and ``missing_kind_value`` count omitted
fields by category. Both kind counts exclude unknown and derived categories.
The first kind count tracks symbolic selectors, the second numeric values.
For example, GNU ``complex*16`` contributes to the first count only.

``--linked`` keeps the same report targets. For MOM6 it adds the
``config_src/external`` stubs, FMS2 interfaces and selected FMS platform,
MPP and time manager sources. For stdlib it links tests and examples
against the generated source modules. These runs append ``/linked`` to
the affected corpus labels. ``dependency_bindings`` counts occurrences
with a known dependency path, grouped by defining file.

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
