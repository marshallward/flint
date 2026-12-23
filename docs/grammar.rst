Fortran grammar and feature history
===================================

The `grammar inventory <grammar.csv>`_ lists the 502 distinct numbered
rules in `J3/24-007 <https://j3-fortran.org/doc/year/24/24-007.pdf>`_,
the Fortran 2023 working document. The first three describe notation.
Rule numbers are specific to this edition. A rule can span several
editions of the language: for example, R1130 includes both the 2018
locality specifiers and the 2023 REDUCE specifier.

The ``review`` column records the evidence examined so far:

* ``notation``: a convention for reading other rules.
* ``unreviewed``: no assessment yet. The implementation may handle it.
* ``head``: statement or construct recognition identified in ``syntax``,
  possibly through a shared category such as ``guard``. Operand coverage
  remains to be checked.
* ``partial``: some structure represented by the frontend, for example
  expression trees, argument spans, declarations or construct pairing.
  Alternatives and context restrictions still need review.
* ``structure``: a dedicated structural inquiry with independent tests.
  The expression reader reports the parse of each operand separately.
* ``gap``: a known missing structural description. The original tokens
  are still available.

These are review notes, not a conformance score. To reproduce the rule
list, use ``pdftotext -layout`` on the linked PDF, match lines beginning
with a line number followed by ``R`` and a rule number, the rule name
and ``is``, and deduplicate by rule number. Clause 5 repeats some rules.
Constraints (``C`` numbers), prose restrictions, deleted syntax and
extensions require separate tests. Important gaps include coindexed
designators, DATA and I/O implied DOs, FORMAT items and statement
functions.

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
``obsolescent`` or ``deleted``. ``allowed`` includes project overrides.
Obsolescent features remain standard and are permitted by default.
For the example above, Fortran 2018 permits DO CONCURRENT and SHARED
but disallows REDUCE. Enabling ``reduce-locality`` leaves its introduction
date and historical status unchanged.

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
