Dependency analysis review
==========================

Scope: native intraprocedural analysis through 0.2.0. Flint can
identify candidate storage dependencies and point to evidence it could
not resolve. Use the results to choose loops for manual review. A
compiler may still reject vectorization for numerical, control-flow,
memory layout or cost reasons.

Reading one loop nest
---------------------

Save this as ``layers.f90``::

    subroutine layers(a,b)
      real, intent(inout) :: a(12,12)
      real, intent(in) :: b(12,12,4)
      integer i,j,k
      do concurrent (j=1:12) local(k)
        do k=1,4
          do concurrent (i=1:12)
            a(i,j) = a(i,j) + b(i,j,k)
          end do
        end do
      end do
    end subroutine

Run ``flint cfg layers --loop-deps layers.f90``. Matching two accesses
to ``a`` requires equal ``i`` and ``j``. Both concurrent loops report
``none-detected``. The update revisits the same element as ``k`` changes.
The subscripts alone give no unique distance along ``k``, so Flint
reports ``unknown`` with ``array-distance-unknown`` there. A reader can
see the accumulation even though Flint has no exact carried edge.
``LOCAL(k)`` gives each outer iteration its own counter.

Now change the inner range to ``i=2:12`` and the first operand on the
right to ``a(i-1,j)``. Two adjacent ``i`` iterations can access the same
element. The missing ``k`` coordinate still prevents a unique vector.
To isolate the shift, use a single ``do concurrent(i=2:12,j=1:12)``
with ``a(i,j)=a(i-1,j)``. Flint reports ``unordered-conflict``. There
is no sequential order between those iterations from which to infer a
read-after-write direction.

Use `the loop report <cli.rst#loop-carried-dependencies>`_ first, then
`the data graph <cli.rst#data-dependencies>`_ for individual occurrences.
An action can participate in multiple conflicts. Its graph node can
also have uncertainty from comparisons with other loop nests. Only
findings applicable to the current loop appear in its summary.

What each pass establishes
--------------------------

* ``control_flow`` builds and validates the graph from expanded source.
  The test and action of a single-line IF have distinct action IDs.
  A reachable unresolved transfer makes the dependency results
  unavailable. An empty result means the query ran.
* ``statement_effect_analysis`` supplies operations, binding evidence,
  selectors, guards and gaps. The dependency passes opt into structured
  concurrent controls. Bounds use the enclosing scope. A mask uses the
  new indices. General statement-effects clients keep the control gap.
* ``reaching_definitions`` searches backwards for each scalar read
  and optionally each write. A definite definition stops a path.
  A possible write can leave multiple candidates and uncertainty.
  ``data_dependencies`` converts these results into candidate RAW,
  WAR and WAW edges. The array and scalar searches share the semantic
  index's declaration identity check, including linked object origins.
* ``array_dependencies`` groups eligible accesses by declaration.
  ``flint_flow`` compares storage paths and selectors; ``loop_distances``
  converts index differences to signed iteration counts. A unique vector
  still requires a control-flow path. The path search checks intervening
  writes. Branch feasibility and intermediate iterations can remain
  uncertain.
* ``loop_dependencies`` checks routes through each header for scalar
  edges. For a known array vector, the first nonzero coordinate identifies
  the carrying loop. Partial constraints can rule out individual axes.
  Conflicts and unsupported accesses retain their own source tokens and
  loop scopes. Report writers format these decisions.

The `native API <frontend.rst>`_ checks the source snapshot and procedure
range before combining results. Loop summaries require write searches
and array analysis. Callers must keep the same linked providers, graph
and file selection throughout a query.

Conservative boundaries
-----------------------

* **Storage identity.** ``TARGET`` permits pointer association. A direct
  access to a target currently stops array analysis even when the indices
  are simple. A pointer can also designate storage through an earlier
  call or a different branch. Ordinary dummy arguments retain their own
  declaration attributes when a caller supplies a target. A matching
  declaration key does not settle general alias questions.
* **Calls.** An interface can indicate a possible argument read or
  write. A pure function can also read host state. Flint retains gaps
  for unexamined effects and does not treat an output argument as an
  unconditional definition. Linking supplies declaration information;
  this phase does not propagate caller storage through callees.
* **Iteration space.** The element solver handles literal subscripts
  and recognized loop indices with constant offsets. Sections, indirect
  indexing, incompatible nests, symbolic steps and missing coordinates
  can prevent a result. Repeated element updates can have several
  possible distances. An omitted edge cannot establish independence.
* **Private state.** Support covers a single local integer counter
  whose counted loop fills the concurrent body. General private
  temporaries, initialization and reduction lifetimes remain open.
  A carried accumulation still needs a separate reduction review.
* **Warnings.** Possible IEEE state changes remain visible even with
  a clear storage result. ``incoming-scalar`` means that an independent
  local's source is uncertain but the enclosing loop contains no
  identified possible write to it. The reaching query keeps its original
  uncertainty. Check warnings and issues even when a carried edge exists.

Correctness checks
------------------

``tests/integration/test_cfg.py`` generates 225 independent two-level
concurrent nests from three strides and five offsets on each axis.
It enumerates actual element coordinates for every pair of iterations
and compares the first differing loop with Flint's report. All 450
loop classifications agreed. The suite also covers competing conflicts
on one statement, aliases, call arguments, target actuals, index
shadowing, masks and partial distances. The conflicting examples test
diagnostics and should not be executed as concurrent programs.

``tests/effects.f90`` checks native overlap and distance queries and
rejects stale, cross-procedure and incomplete inputs. Run
``make -j16 check-all source-views`` for the project checks.
The regression fixtures require no external scientific source tree.

Scientific code check
---------------------

The local MOM6 checkout was based on ``be161def2`` with local changes.
These measurements describe that checkout and preprocessing selection.
From the Flint repository, set ``MOM6`` to the checkout root and run::

    build/flint cfg MOM_barotropic::btstep --loop-deps --json \
        "$MOM6/src" "$MOM6/config_src/memory/dynamic_symmetric"
    build/flint cfg MOM_barotropic::btstep --data-deps --json \
        "$MOM6/src" "$MOM6/config_src/memory/dynamic_symmetric"

Of 240 reachable loops, five had 23 carried candidates, 93 reported
``none-detected`` and 142 remained ``unknown``. All 5,174 edges
(5,065 scalar and 109 array) and all carried candidates matched the
baseline at ``5a05574``. The reporting and input checks preserved
the classifications on this procedure.

Of 92 concurrent loops, 61 reported ``none-detected``; 41 of those
still had warnings. For the remaining 31, grouping by the distinct
array causes on each loop gives:

============================  =====
Array causes                  Loops
============================  =====
Pointer only                     11
Target only                       8
Call argument only                5
Multiple array causes             4
No array cause                    3
============================  =====

Other issues can coexist with each group. For example, line 1299
reads the pointer ``uh0``, line 1369 passes elements to ``find_uhbt``,
and line 2095 reads the target ``eta``. The table counts loop headers.
One access can affect several enclosing loops.

Counted loop precision on MOM6
------------------------------

For a separate comparison on MOM6 ``a90e165cf``, run::

    build/flint cfg MOM_barotropic::btstep --vectorize --json \
        "$MOM6/src" "$MOM6/config_src/memory/dynamic_symmetric"

Against Flint ``35189bc``, unresolved loops fell from 207 to 102
out of 308. Of the 105 reclassified loops, 84 were outer loops and
21 were candidates requiring warning review. All carried dependencies
were unchanged. Of the 102 remaining unresolved loops, 90 had array
issues and 12 had only scalar uncertainty.

For example, at line 877 the inner loop reads ``isvf`` and ``ievf``.
Their definitions are uncertain, but the outer loop cannot change
those independent locals through any modeled write. The inner loop
also initializes its own counter before the body can observe it.
The latter check requires the inner loop to fill the outer body,
excludes references to the counter in either header's expressions
and rejects uncertain calls or competing writes.

Read-only pointer and TARGET inputs
-----------------------------------

On the same ``a90e165cf`` checkout and command, compared with Flint
``fac3a61``, 102 unresolved loops fell to 84. Fourteen reclassified
loops read pointer elements and four read ``TARGET`` elements. Eleven
became SIMD candidates with warnings and seven were outer loops. All
308 loops retained their carried dependency lists. The number of
unresolved loops reporting ``array-pointer`` fell from 56 to 34;
eight lost that issue but still had other unresolved effects.

At line 1231, the indirect read of ``uh0(I,j,k)`` cannot overlap the
local destination ``uhbt(I,j)``. This leaves the inner ``I`` loop with
a warning. The ``k`` loop still needs a separate review of repeated
updates to the same element. At line 2099, the write through ``ADp``
remains unresolved. The check requires independent local destinations
throughout each counted loop, including all reachable branches. It
does not identify a pointer's target or compare two indirect writes.

Repeated element updates on MOM6
--------------------------------

Using the same MOM6 checkout and ``--vectorize --json`` command,
all 16 loops with ``array-distance-unknown`` at Flint ``978e57b``
moved to dependency review. Unresolved loops fell from 84 to 68
and loops with dependencies or conflicts rose from 27 to 43. All
173 earlier carried edges were preserved; 45 candidates were added.
The loops at lines 1106 and 1117 still have separate scalar issues.

Fourteen loops revisit elements across ``k``. At line 1230 the
``j,k,I`` nest updates ``uhbt(I,j)`` and ``ubt(I,j)``. The candidate
distance ``[0,1,0]`` leaves the inner ``I`` loop free of those edges.
The remaining two loops, at lines 1171 and 1914, shift an array
subscript across ``J``. Their inner starts are invariant, so equal
inner indices correspond to equal iteration numbers. These shifted
accesses have distance ``[1,0]`` and receive no reduction suggestion.

This refinement applies to counted nests. It leaves mixed concurrent
nests such as ``layers`` above, multiple omitted axes, variable steps
and unverified changes in inner starts for further analysis.

Reduction candidates on MOM6
----------------------------

On the same ``btstep`` input, ``--vectorize`` identified 28 real
sum candidates in 17 loops: 20 array elements in the 14 repeated
update loops and eight scalars in three other loops. For example,
the loop at line 1839 accumulates ``sum_wt_accel`` and
``sum_wt_trans``. Its shifted updates to ``wt_accel`` and ``wt_trans``
remain separate dependencies. All 308 loop priorities and 218 carried
edges matched Flint ``d88b520``. These counts describe patterns in
the source; reassociation still requires numerical review.

0.2.0 feature freeze
--------------------

Compared with ``e83ad66``, unresolved loops in ``btstep`` fell from
68 to 46. Of the 22 reclassified loops, 18 are outer loops and four
are inner loops with pointer destination warnings. Eight loops in all
have this warning. For example, ``ADp%bt_cor_u(I,j) = Coru_avg(I,j)``
reads an independent local array. Writes with potentially aliased
inputs still require review. Flint suggests private copies of
``visc_rem`` at three levels of the nest at line 1096. All 218
carried dependencies and 28 reduction candidates remain.

The following measurements used GNU Fortran 16.2.1 and four OpenMP
threads. Times are median wall milliseconds for three runs after one
warm-up of ``cfg NAME --vectorize --json``, including project loading.
The procedure counts come from ``complexity --json`` on the same
source selections. All four complexity reports and every loop's
carried dependencies matched the baseline.

===========  ==========  =====  =========  =====
Project      Procedures  Loops  e83ad66    0.2.0
===========  ==========  =====  =========  =====
MOM6               2625    308        374    389
FMS                2787    121        355    348
LAPACK             2139    124        651    630
stdlib             6763    124        652    674
===========  ==========  =====  =========  =====

* MOM6 ``a90e165cf``: ``MOM_barotropic::btstep`` with ``src`` and
  ``config_src/memory/dynamic_symmetric``.
* FMS ``370bbf66``: ``diag_manager_mod::diag_send_data`` with
  ``test_fms`` excluded because its include names are ambiguous.
* LAPACK 3.12.0: ``CLANHF`` in ``SRC``.
* stdlib ``7aee5222``: ``stdlib_lapack_blas_like_mnorm::stdlib_clanhf``
  in generated ``src`` with ``-Iinclude`` and Fypp maximum rank four.

These timings sample one procedure per project. The two CLANHF
implementations exercise closely related code.

Architecture and complexity
---------------------------

At the feature freeze, ``build/flint complexity --openmp -I build src/effects/``
measured cyclomatic complexity 64 for ``collect_effects``, 58 for its
internal ``occurrence``, 37 for ``analyze_reaching``, 32 for scalar
``collect`` and 29 for ``summarize_loops``.
These counts measure decisions in source code.

The first phase identified three maintenance concerns:

1. The scalar and array passes each request effects. A shared pass could
   save repeated expression work, but retaining every statement's
   selectors would increase memory use. Measure both costs before
   introducing a cache. Preserve the inexpensive read-only query.
2. Scalar reaching searches predecessors. Array ordering and scalar
   loop attribution search successors with different rules for kills,
   latches and mandatory inner iterations. Sharing adjacency construction
   is plausible; merging their stopping rules risks losing dependencies.
3. Comparing every access with earlier accesses to the same declaration
   can require quadratically many pairs, plus path searches. Loop summaries
   also scan edges per header. Profile large procedures before adding
   more expensive comparisons or retaining additional graph state.

The `architecture measurements <architecture.rst#dependency-analysis-at-81f4863>`_
quantify these costs. The combined inquiry now shares collection and
forward indexing. Pair comparison remains a scaling concern.

This phase ends at candidate dependencies and review diagnostics.
General pointer association, interprocedural storage tracking, stronger
affine solving, proving reduction safety and automatic privatization require
separate designs. Preserve the distinction between absent evidence,
an unresolved effect and a known conflict in any future vectorization
or task report.
