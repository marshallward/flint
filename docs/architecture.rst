Architecture review
===================

This review starts at ``91dfa45``, before the next pass through Clause 8.
The central question was where to make a decision once so that all inquiries
can use the answer. For example, the lower bound of a declared array can
affect a section, a dummy argument and an imported constant. Each consumer
needs the same arithmetic. Only the declaring scope knows what a name in
the bound means.

Following a declaration
-----------------------

Consider a provider with ``integer, parameter :: n = m + 1`` and
``real :: x(0:n)``. A client imports ``x`` and has a local ``m``.

* **Recognize** identifies statements, scopes and declaration boundaries.
  Structural indexing can stop here. Physical records retain comments,
  continuations and inactive branches. Logical and expanded views carry
  provenance back to the source.
* **Parse** identifies the entity and the expression spans in its declaration.
  The declaration reader and expression parser own their respective syntax.
  Expression trees preserve grouping and operand order. Subsequent stages
  use parallel arrays indexed by node.
* **Bind** establishes which declaration a name denotes. A token number
  belongs to one view. A project summary owns the spellings it will need
  after the provider's view is gone. Linked units borrow those summaries.
  An unavailable explicit import can still supply an origin and a rename.
  Supply Fortran source or interface stubs for additional evidence. Flint
  never reads compiled module files.
* **Infer** refines the bound in the provider's scope. The client's ``m``
  cannot fill a gap there. Even when ``n`` remains unknown, rank one and
  the written lower bound zero can be known. ``array_characteristics``
  stores these independent answers. ``array_values`` reads declarations;
  ``bound_expressions`` holds deferred operations and the lookup contract.
* **Effects** uses the resolved object and any selection to describe
  operations. For example, input to an element can define it on success
  and leave it undefined on error. The same phase handling now covers
  explicit input and implicit namelist members. ``SIZE=`` has a separate
  end-of-record definition. Event order does not prescribe evaluation order.

The `native API <frontend.rst>`_ describes lifetimes and workspace reuse.
Keep owners with the ``target`` attribute alive and unchanged while using
borrowed handles. Indexing, binding and individual semantic inquiries
remain independently useful; a client need not request all five stages.

Which decisions to share
------------------------

``type_fact%set_specification`` copies the written type and selector from
a local declaration. ``linked_characteristics`` works from owned project
data. Both leave processor assumptions to the selected analysis. Resolving
an explicit kind requires the declaration's environment, even when two
selectors have identical spelling. ``set_bounds`` takes rank separately
because a summary can omit the detailed bounds.

``integer_values`` centralizes checked operations. Local evaluation walks
the original tree. Deferred bounds retain a compact sequence of operations
with owned names. Supported pure functions retain dummy positions instead
of names. The latter two use one stack. The implementation limits include
128 terms, 16 scalar arguments and depth 24. Local and linked work budgets
are 512 and 256 respectively. Exhaustion yields unknown evidence. Computing
an integer does not establish that an expression meets the requirements
of subclause 10.1.11 or 10.1.12.

``procedure_interfaces`` owns the record definitions. Its submodule
``interface_reader`` captures characteristics in the declaring view.
Local construction publishes the complete table with ``move_alloc``;
a recursive inquiry cannot see a partially populated table. Binding-only
indexes avoid this work. ``procedure_resolution`` shares candidate
precedence between calls and defined assignment. The two retain distinct
argument association rules. An uncertain competing candidate can prevent
selection. Selection, validity, result characteristics and body effects
remain separate answers.

Source tree
-----------

Start at ``src/main.f90`` for the executable or ``src/frontend/`` for
the public analysis API. The directories group related work. A single
directory can contain modules at several compilation stages.

* ``lexical/`` owns the scanner, token helpers and generated scanner table.
  ``source/`` handles physical records, source selection and continuations.
  ``preprocess/`` selects branches and expands macros.
* ``syntax/`` recognizes statements, program units and expression structure.
  Its ``semantic_views`` connects expanded tokens to the original source.
* ``semantics/`` binds names and infers types, shapes and procedure interfaces.
  ``intrinsics/`` supplies the intrinsic catalog and argument rules.
  ``effects/`` tracks access, storage, lifetimes and flow.
* ``project/`` links summaries, composes includes and builds call graphs.
  ``frontend/`` exposes these operations to clients.
* ``format/`` proposes and applies edits. ``diagnostics/`` checks lines and
  formatting proposals. ``documentation/`` extracts, checks and renders docs.
* ``cli/`` handles commands and configuration, ``output/`` renders reports,
  and ``platform/`` handles paths, file replacement and process termination.

For token comparisons, import ``same_name`` from ``declarations``.
The CLI reads feature names and standard labels from ``feature_catalog``
and formatting rule names from ``format_rules``. The corresponding
``language_profile`` and ``policy`` types live alongside their catalogs.
``project_queries`` supplies navigation modes. These modules compile
independently of analysis. The existing ``declared_types``, ``flint_standards``,
``flint_project`` and ``formatting`` exports remain available to library clients.

The argument parser and report writers share settings in ``report_options``.
``cfg_command`` selects procedures and runs the requested analyses.
Structural queries use the expanded syntax and control-flow graph.
``--reaching``, ``--data-deps``, ``--loop-deps`` and ``--vectorize`` also build a
semantic index and use project lookup for multi-file input.
``cfg_output`` renders structural graphs and diagnostics. Separate
writers render reaching definitions, data graphs and loop summaries.
See the `dependency analysis review <dependency-review.rst>`_ for the
evidence each pass consumes and the limits of its conclusions.

Keep Fortran basenames unique: the Makefile puts objects in one build
directory. Make discovers ``src/*.f90`` and ``src/*/*.f90``. Files in
``cli/``, ``output/`` and ``platform/`` belong to the executable, along
with ``main.f90`` and the two documentation commands ``doc_checks.f90``
and ``rst.f90``. All other Fortran sources go into the frontend archive.
Keep checked-in includes next to their consumers.

Build prerequisites
~~~~~~~~~~~~~~~~~~~

GNU Make reads ``mk/dependencies.mk`` directly. A normal build needs
neither Python nor a previous Flint executable. After changing module
providers, ``USE`` statements, submodule parents or Fortran includes, run::

    make update-dependencies
    make -j4 check-all

Commit the generated fragment with the source changes. The integration
suite runs ``make check-dependencies`` to report stale rules without
rewriting them. The Makefile still owns compiler settings, library and
executable membership, generated headers and standalone scanner builds.

Run the update as a separate invocation. It reuses ``build/flint`` if
present, otherwise it builds Flint with the checked-in rules. If the
current tree cannot build, supply a working binary by path::

    make update-dependencies DEP_FLINT=/path/to/flint

With an existing binary a standalone update skips reading the old fragment,
so it can also restore a deleted file. Both maintenance targets prepare
``version.inc`` and ``explanations.inc`` in the selected ``OUT`` directory.
The native `dependencies command <cli.rst#compilation-dependencies>`_
records headers during include expansion, including empty files. Neither
maintenance target needs Python. The supplied executable must support
``flint dependencies``.

Each object depends on the objects providing its direct imports. The same
compiler invocation produces the object and its module files. Keeping all
direct edges makes a change to an import visible in the generated diff
even if another dependency already enforces the same compilation order.

Inspecting the graph
~~~~~~~~~~~~~~~~~~~~

After building, run ``build/flint coupling --openmp -I build src/`` to
rank modules by direct consumers. Use ``--json`` to inspect the adjacent
modules. The `coupling report <cli.rst#module-coupling>`_ keeps modules
in the same file separate. The build graph below groups them by file.

Run ``make source-graph`` to regenerate the file graph from Flint's
``dependencies --json --openmp`` output. Each arrow points from
a consumer to a local module provider or submodule parent. For example,
include composition and project summarization have independent callers::

    procedure_sources ----> inclusion <---- flint_project
                                                  |
                                                  v
    flint_analysis --------------------------> project ---> project_reader
                                                  |
                                                  +-------> project_summary

``inclusion`` composes a view and maps source locations. The navigation
scan in ``flint_project`` summarizes that view, falling back to the primary
view and its preprocessing history when no joined view was needed.

With Graphviz installed, run ``make source-views`` and open
``build/source-views/index.html`` for a weighted directory matrix,
internal diagrams, dependency layers and per-file coupling counts.
Two directories can depend on each other through different files
without introducing a compilation cycle. The matrix highlights these
pairs for inspection.

The full DOT file includes every direct edge. With Graphviz installed,
hide edges already implied by longer paths for a smaller diagram::

    tred build/source-graph.dot | dot -Tsvg -o build/source-graph.svg

``make check-integration`` runs the graph check in CI. It checks for
cycles, missing providers, duplicate source basenames and dependencies
from the frontend archive on executable-only sources. C and external
compiler modules are outside this graph.

Dependency review
-----------------

Separating name storage from preprocessing
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The first native coupling report showed that ``project_names`` had
two direct dependencies and seven in total. Its only import from
``preprocessing`` was the ``string`` type. Moving that type to
``string_values`` reduced the total to two and reduced the number
of direct or indirect consumers of ``preprocessing`` from 62 to 38.
``preprocessing`` still exports ``string`` for existing clients.

Growth in shared dependencies
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The first five native source snapshots were measured with the same
Flint scanner. The last row uses ``make source-graph`` at that revision.
A direct edge counts once per consumer/provider file pair,
even if several statements import the same module.

===========  =====  ======  ==============  =======
Revision     Files  Direct  Mean per file   Reduced
===========  =====  ======  ==============  =======
``1f4575d``     29     116            4.00       47
``961444f``     60     298            4.97       99
``80a030b``    104     617            5.93      196
``91dfa45``    110     690            6.27      208
``231fe38``    121     808            6.68      232
``81f4863``    151     973            6.44      300
===========  =====  ======  ==============  =======

Of the 191 additional edges between ``80a030b`` and ``231fe38``, 123
run from new files to existing providers. Among the original 104 files,
24 edges appeared and 17 disappeared. For example, nine of the 17 new
files consume ``semantic_views``. These are compile-time relationships;
the counts do not measure how often a procedure runs.

Earlier review
~~~~~~~~~~~~~~

These counts are the distinct other native source files reachable by
following local USE statements and submodule parent links under ``src/``
at the time of the review.
They describe compilation dependencies, not runtime calls or timings.

========================  ======  =====
Consumer                  Before  After
========================  ======  =====
``statistics``                41     16
``flint_source``              47     26
``flint_macros``              58      8
``procedure_interfaces``      34     30
``project_model``             35     32
``project_reader``            38     35
``symbols``                   40     38
``expression_types``          69     63
``expression_bindings``       51     53
``flint_semantics``           83     86
========================  ======  =====

The largest reductions came from importing records from their defining
modules. Routing a declaration label through the symbol index previously
made small consumers depend on interface reading. Some aggregate modules
reach more files as shared decisions move into dedicated modules.

Project navigation and documentation share ordered edges in ``call_graph``.
Only the documentation exporter adds page identifiers and rendering
options. Parsing comma-separated formatter rule names and exiting on bad
CLI input belong to ``format_config``. The frontend archive no longer
includes the graph exporter or the CLI termination helper.

The unused-code review checked compiler warnings, included source,
examples, tests and foreign callers. Internal forwarding exports and
the separate interface readiness flag could go. Apparent orphans such
as ``scan_files`` and ``index_files`` have consumers outside the main
Fortran call graph. Retain those entry points and callback arguments
required by their interfaces.

What the checks establish
-------------------------

The ``91dfa45`` and ``7a82f8b`` executables produced byte-identical
assignment detail files on the same inputs: 337,221 standalone rows
including Flint, MOM6, LAPACK, LFortran and generated stdlib, and
175,532 rows in the linked MOM6 and stdlib survey. These populations
overlap. Comparing both binaries against the revised Flint source
separates changed analysis from changed input. Reproduce with
``tools/corpus.py --assignments --review --cli PATH --stdlib DIR --details FILE``
and repeat with ``--linked --corpus mom6 --corpus stdlib``.
Matching reports can preserve existing mistakes. The independent
`completeness review <completeness.rst>`_ still has 203 observed answers,
four missing and zero contradicted.

Using the standalone MOM6 selection in the `Effects review
<effects-review.rst>`_ with six OpenMP threads, alternate binary order
and discard one warmup per binary and command. Median elapsed time and
median peak resident memory on the review machine were:

=======================  ===========  ===========  ===========  ===========
Command                  Old (ms)     New (ms)     Old (KiB)    New (KiB)
=======================  ===========  ===========  ===========  ===========
``index`` (12 runs)             27.1         27.0       23,308       23,660
``tag --assignments``          605.8        603.3       73,390       74,210
=======================  ===========  ===========  ===========  ===========

The assignment measurement used eight runs per binary. Both commands
sent output to the null device. Differences were within run-to-run
variation; the measurements support retaining the current indexing path.

Run ``make self-analysis`` alongside the external corpora. At ``7a82f8b``
Flint reports 6,394 valid, 1,489 unknown and zero invalid ordinary
assignments, plus 113 pointer assignments counted separately. The valid
share fell from 81.3% to 81.1% as the source changed. Dispatch (674),
operands (427) and destinations (318) account for most unknowns.

One reason to keep this target is visible in the new reader::

    build/flint tag --dependencies --json --cpp --openmp src/ |
        grep 'interface_reader.f90' | grep 'missing_binding' | head -1

In ``sig%opening=s``, ``sig`` and ``s`` are dummy arguments of the
ancestor module's interface body for ``read_interface``. The separate
module procedure inherits them. Flint misses those bindings and the
component access. The file contributes 233 accesses with missing bindings;
these are individual reports, not 233 independent defects.

Next pass through Clause 8
--------------------------

Start with declaration identity. A declaration, a separate attribute
statement and a dummy argument list can all contribute evidence for
one entity. Record the source of each contribution before merging it:
a combined positive attribute mask cannot explain a repeated or
conflicting attribute. Preserve explicit absence, missing information
and an implicit default as distinct cases. Include an ancestor interface
and its separate implementation in the tests for identity across scopes.

Use the `declaration review <declaration-review.rst>`_ to select paired
conforming and violating examples. Of 125 numbered constraints, 32 have
related executable probes. Check the applicable normative paragraphs
separately, especially for implicit typing, initialization, lifetime and
storage association. A related probe need not exercise every condition.

Keep declaration validation independent of the Effects inquiry. For
example, a persistent object can have an initializer without being
defined again on each entry. The large statement Effects implementation
still shares mutable context across internal procedures. Further splits
should first pin down phase, evidence and certainty for each event.
An empty coverage gap mask cannot establish transformation safety.

Dependency analysis at 81f4863
------------------------------

Start with the lifetime of statement effects. The array pass keeps
copies of temporary buffers long after it has extracted the accesses.
This is the best localized change to make before adding another
consumer. The `dependency review <dependency-review.rst>`_ describes
the analysis contract and the MOM6 input used below.

Where the work goes
~~~~~~~~~~~~~~~~~~~

The native source tree grew by 1,940 lines from ``bec5af8`` through
``81f4863`` (tracked ``.f90`` and ``.inc`` files under ``src``).
Of those, 1,563 were in ``src/effects``. The file graph still separates
the structural inquiry from semantic analysis: ``control_flow`` reaches
17 other source files, compared with 94 for ``reaching_definitions``
and 98 for ``loop_dependencies``. Keep structural CFG queries usable
without project linking.

For ``MOM_barotropic::btstep``, the scalar and array passes each
requested statement effects 1,460 times. Each pass reuses one result
and workspace. Each also avoids repeating the query when a single-line
IF supplies two consecutive CFG actions. The duplicate work occurs
**between** the passes.

I timed the three calls in ``cfg_command`` with a temporary instrumented
GNU Fortran build (``-O3``, 64-bit ``system_clock``). These medians
cover four runs per build, alternating which build ran first. Source
loading, project linking, semantic index construction and report output
are outside the intervals.

==============================  ===========  ==============
Pass                            Current ms   Prototype ms
==============================  ===========  ==============
Reaching definitions                  19.69           20.38
Data graph including arrays           17.04           13.10
Loop attribution                       1.59            1.58
==============================  ===========  ==============

The prototype changed only the data graph's retained copies. The
other timings illustrate run-to-run variation. Each pass that collected
effects spent about 11 ms inside ``statement_effects``. Timing one
procedure does not establish a whole-project speedup.

1. Separate scratch capacity from retained evidence
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``flint_effects`` grows arrays as needed. Resetting the counts lets
the next statement reuse that space. In ``array_dependencies``,
``capture`` uses ``allocate(rec%effects,source=r)`` for each action
that needs later comparisons. This copies every allocated slot,
including those left over from a larger statement. A large expression
early in a procedure can therefore increase the cost of many later
assignments.

For 295 retained actions, summing ``size`` times element
``storage_size`` in bytes for events, subjects, selections and controls
gave 15,266,624 bytes. The active prefixes occupied 632,968 bytes.
The prototype kept the snapshot, statement number and active subjects,
selections and controls. The three arrays occupied 526,192 bytes.
These are array payloads only; descriptors, allocation overhead and
the rest of the process are excluded. Both ``--data-deps --json`` and
``--loop-deps --json`` matched the original reports byte for byte.

For production, start with a compact copy of **all** active entries
and metadata. That preserves a complete ``statement_effects`` value
and costs about 107 KB more than the prototype here. Dropping the
events is appropriate only if the receiving type or interface makes
clear that the result is solely for comparing accesses. Test a large
statement followed by many small assignments and check that earlier
copies survive workspace reuse.

2. Give the combined query one owner
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

``cfg_command`` currently coordinates the semantic index, selected
file, reaching results, graph and loop summaries. A future advisory
report should call a native procedure that owns this sequence. Keep
the existing individual inquiries for clients that need only one stage.
``flow_origin`` checks the snapshot and procedure range; it cannot detect
different project providers selected for the same source. Scope any
reuse to one query on the selected view.

After compacting copies, try feeding both collectors in a single
reachable-action walk. Keep scalar and array eligibility separate.
The scalar pass needs guarded and implicit events, including events
without a token. The array pass needs the selected element and the
action's token span. Check split IF tests and actions, masks, aliases,
and warnings against the separate passes. A ``--reaching`` request
must still skip array comparisons and write searches.

3. Keep traversal policy local
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The array and loop passes independently build block ownership and
successor lists. Share that indexing if a combined query needs it.
The array path search stops at a definite overwrite of the element;
the scalar route search must also account for required execution of
inner loops. A shared search would need to preserve both policies.
At 1.59 ms for the complete loop pass, this is a lower priority.

The array pass considered 2,937 pairs on ``btstep``. Only 526 reached
the distance solver after checking nest compatibility. A synthetic
``do i=1,20`` containing 100, 200 and 400 copies of ``a(i)=a(i)+1``
required 15,050, 60,100 and 240,200 distance queries respectively.
These counts include each writer paired with itself. For routines with
many accesses to one declaration, measure repeated header parsing and
path searches before choosing an index. Pruning pairs across nests
must preserve uncertainty on their shared enclosing loops.

4. Keep numerical and storage decisions visible
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

The effects collector and its internal ``occurrence`` procedure rank
third and ninth in the native complexity report. Extracting branches
without changing their shared mutable state would leave an important
coupling in place: ``emit`` reads the current subject, phase, evidence,
dummy slot and conditional flags. Pin down those fields in tests before
moving individual event producers. An advisory report should consume
the existing loop issues, warnings and carried edges together. In
particular, 41 of the 61 concurrent loops with ``none-detected`` in
the measured procedure still have warnings.

Results after refactoring
~~~~~~~~~~~~~~~~~~~~~~~~~

The combined ``analyze_dependencies`` query now streams each reachable
statement's effects to both collectors. The array collector saves only
active entries, including events, for actions that need comparisons.
On ``btstep`` this brings the retained array payload to 632,968 bytes
and reduces effects requests from 2,920 to 1,460. Array ordering and
loop attribution share a ``flow_successors`` index and keep their own
search rules. Standalone ``--reaching`` skips both array collection
and write searches.

Repeating the alternating four-run comparison through ``fcb239b``
gave median times of 39.13 ms for the original three passes together
and 23.31 ms for the combined query. The original instrumented build
also counted individual effects calls and copied bytes; the new build
timed just the combined call. Treat this as an estimate for one
procedure, excluding loading and linking. Both dependency JSON
reports matched byte for byte.

``io_effects`` now derives transfer phases from a single guarded event.
Expression classification reads the workspace without changing the
current subject or predicate. Cyclomatic complexity dropped from 78
to 64 for ``collect_effects`` and from 63 to 58 for ``occurrence``.
Both still coordinate several event producers. The quadratic access
pair comparison described above also remains.
