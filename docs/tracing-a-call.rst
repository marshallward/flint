Which time-stepping scheme does MOM6 use?
=========================================

Suppose you're looking at a routine called ``step_MOM_dyn_split_RK2b``
in `MOM6 <https://github.com/NOAA-GFDL/MOM6>`_, the Modular Ocean Model.
You've found the calculation you want to investigate. **Does your
experiment actually use it?**

We'll find the caller, read the conditions around the call, and trace
one of those conditions back to the name and default value of a model
parameter. You can do this with the `standalone Flint command
<../README.rst#build-and-install>`_ and a copy of the source. You don't
need to compile MOM6 or download any model input data.

Get the source
--------------

If you already have MOM6, start in its top-level directory. Otherwise::

   git clone --depth 1 https://github.com/NOAA-GFDL/MOM6.git
   cd MOM6

The examples use `MOM6 revision 13ecaef
<https://github.com/NOAA-GFDL/MOM6/tree/13ecaef4939b170767bd76c67d1ea08123fdeeef>`_
without submodules. Line numbers and counts may differ in your checkout.

Get your bearings
-----------------

Start with a summary of the source tree::

   flint index src/

This checkout has 261 files, 253,717 lines and 2,175 subroutines.
By default Flint counts statements on both sides of preprocessor
conditionals. To see one configuration, tell Flint where MOM6 keeps
its framework headers and which version of ``MOM_memory.h`` to use::

   flint index -I src/framework -I config_src/memory/dynamic_symmetric src/

The statement count drops from 173,177 to 173,068. The line count stays
the same because it measures the files on disk. The include paths apply
only to this command. Each command reads the source directly, so you
can also start with a search.

Find the call
-------------

Search the whole tree using just the procedure name::

   flint find step_MOM_dyn_split_RK2b src/

There are five matches, but only **one call**:

* In ``src/core/MOM.F90``, line 85 imports the routine and line 1343 calls it.
* In ``src/core/MOM_dynamics_split_RK2b.F90``, line 274 makes it public,
  line 291 starts its definition and line 1172 ends it.

``find`` matches whole Fortran names, ignoring case. The very similar
``step_MOM_dyn_split_RK2`` doesn't appear in the results. To see where
the call sits in the driver, outline the caller's file::

   flint outline src/core/MOM.F90

Here are the relevant entries::

    546  ├── subroutine step_MOM
   1201  ├── subroutine step_MOM_dynamics
   1533  ├── subroutine step_MOM_tracer_dyn

Line 1343 falls inside ``step_MOM_dynamics``. Now ask for 14 lines of
context on each side of the match so we can see the enclosing tests::

   flint find step_MOM_dyn_split_RK2b -C 14 src/core/MOM.F90

With the argument lists and intervening calculations abbreviated, the
choice looks like this::

   if (CS%do_dynamics .and. CS%split) then
     ...
     if (CS%use_alt_split) then
       call step_MOM_dyn_split_RK2b(...)
     else
       call step_MOM_dyn_split_RK2(...)
     endif
   elseif (CS%do_dynamics) then
     ...

The two routines are alternatives. Even when split time stepping is
enabled, the model takes the RK2b branch only if ``CS%use_alt_split``
is true.

For a shortcut next time, ask Flint for the callers directly::

   flint callers step_MOM_dyn_split_RK2b --depth 2 src/core/

This works across modules and shows each caller once per parent, even
if it makes several calls. Use ``flint uses step_MOM_dyn_split_RK2b
src/core/`` when you want individual import and call locations instead.

Trace the switch back to the experiment
---------------------------------------

What sets that flag? Search for the component on ``CS``, this time with
enough context to read a continued parameter definition::

   flint find 'CS%use_alt_split' -C 4 src/core/MOM.F90

Of the six matches, look at the one in ``initialize_MOM`` around line
2504. Two adjacent calls to ``get_param`` connect the internal names
to the settings an experiment supplies. With the descriptions omitted::

   call get_param(param_file, "MOM", "SPLIT", CS%split, &
                  ..., default=.true.)
   call get_param(param_file, "MOM", "SPLIT_RK2B", CS%use_alt_split, &
                  ..., default=.false., do_not_log=.not.CS%split)

Try ``flint find SPLIT_RK2B src/core/MOM.F90``. It returns no matches
because ``"SPLIT_RK2B"`` is a string, not a Fortran identifier.
Following the component brings you to the string and its default together.

**With dynamics enabled and these two defaults, MOM6 calls RK2, not
RK2b.** To check a particular experiment, look at its effective values
of ``SPLIT`` and ``SPLIT_RK2B``. Both must be true to take the RK2b
branch. These are runtime settings: passing ``-DSPLIT_RK2B`` to Flint
would define a preprocessor macro instead.

Keep a reference for later
--------------------------

If you'll be working on the time stepper, generate reference pages and
call graphs for the core modules. Use a fresh output directory; Flint
replaces pages with matching names::

   flint docs generate -I src/framework -I config_src/memory/dynamic_symmetric \
       --markup doxygen --call-graphs dot --index index.rst \
       -o ../mom6-reference src/core

Open ``../mom6-reference/mom_dynamics_split_rk2b.rst`` in a text editor.
Under ``step_MOM_dyn_split_RK2b``, the **Called by** entry names
``MOM::step_MOM_dynamics``. Flint resolved the call across the two modules.
The graph records a possible call; the conditions we read in the source
explain when it happens. Only ``src/core`` was included in this reference.

If you have Graphviz, render the caller graph as an SVG::

   dot -Tsvg ../mom6-reference/callers-*rk2b*step*.dot -o ../rk2b-callers.svg

For a follow-up, try ``flint find 'CS%use_RK2' -C 8 src/core/MOM.F90``.
Which two routines does MOM6 choose between when ``SPLIT`` is false?
