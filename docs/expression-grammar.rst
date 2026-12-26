Expression grammar
==================

Flint needs to answer two different questions about ``a + (b*c)``:
which operation groups more tightly, and did the author write parentheses?
Multiplication already has higher precedence than addition. Only the
source answers the second question.

The `expression regions <cli.rst#expression-regions>`_ identify top-level
spans. The experimental `tree reader <cli.rst#expression-trees>`_ parses
one such span at a time. The examples below are tests for that reader.
Rule numbers refer to `J3/24-007 <https://j3-fortran.org/doc/year/24/24-007.pdf>`_.

Who owns the parentheses?
-------------------------

In ``call update((x))``, the CALL statement owns the outer parentheses
(R1521). The argument is ``(x)``. The expression grammar recognizes that
whole argument as a parenthesized primary (R1001), with ``x`` inside.
Flint already reports the three argument tokens ``(``, ``x``, ``)``.

In ``y = f((x))``, the assignment supplies the whole right-hand side.
The expression parser now has to recognize both pairs. Assuming ``f``
denotes a function, the result should look like this::

    function reference: f
      argument
        parenthesized expression
          name: x

Both paths should use the same reader for ``(x)``. Keep the statement
regions disjoint. Discover nested expressions while reading their enclosing
grammar, so a consumer visiting each region sees each occurrence once.

What the tree preserves
-----------------------

Here ``group`` means a pair of explicit grouping parentheses. The other
parentheses in the right column are just notation for tree children.

==================  ===================================
Source              Expected structure
==================  ===================================
``a + b*c``         ``add(a, mul(b, c))``
``a + (b*c)``       ``add(a, group(mul(b, c)))``
``a + (b * c)``     ``add(a, group(mul(b, c)))``
``a + ((b*c))``     ``add(a, group(group(mul(b, c))))``
``-a*b``            ``neg(mul(a, b))``
``(-a)*b``          ``mul(group(neg(a)), b)``
``-(a*b)``          ``neg(group(mul(a, b)))``
``-a**2``           ``neg(pow(a, 2))``
``a**b**c``         ``pow(a, pow(b, c))``
``a .EQ. b``        ``eq(a, b)``
``a == b``          ``eq(a, b)``
==================  ===================================

Whitespace between tokens belongs to the liminals. Synonymous relational
operators (R1014) share one operator code. Keep the operator token index
so a consumer can still distinguish ``.EQ.``, ``.eq.`` and ``==``.
Retain every grouping pair, operand order and literal spelling.

In MOM6, explicit parentheses around a product can express an intention
to discourage fused multiply-add. A source query can identify that
spelling without predicting compiler behaviour. Grouping alone does not
guarantee intermediate rounding (see `J3/26-126r1
<https://j3-fortran.org/doc/year/26/26-126r1.txt>`_).

Reading an expression
---------------------

Read the precedence levels in R1001–R1024. From tightest to loosest:

* A primary can have a defined unary operator. Power associates to the
  right. Multiplication and division associate to the left.
* A leading intrinsic sign applies to the first multiplicative term.
  Addition and subtraction follow. Treat ``a**-b`` as an extension outside
  the standard grammar; ``a**(-b)`` has an explicit grouped exponent.
* Concatenation precedes a single optional relational comparison.
  Then come ``.not.``, ``.and.``, ``.or.``, equivalence and
  non-equivalence, followed by defined binary operators.

For a name followed by parentheses, consult available bindings for that
occurrence in its scope. An array element, a function reference and a
structure constructor can all be written ``f(i)`` (R911–R912, R1520,
R756). If the evidence is insufficient, retain the name, delimiters and
items with an unresolved interpretation. A complete parse can have
unresolved names. Check a linked map with ``valid_for(view)`` before use.

The enclosing production determines how to read each item:

* ``f(x+y, mask=a>0)``: retain the keyword separately from its value
  (R1523). R1524 also allows non-expression arguments.
* ``a(i+1:j-1:2)``: a triplet has lower, upper and stride slots (R922).
  Preserve omitted endpoints in ``a(:j)`` and ``a(i:)``.
  ``a(@lo:hi)`` keeps the same slots on a multiple triplet (R923).
* ``a(i)[p,stat=s]``: keep the image selector (R926) separate from the
  ordinary subscripts. Its cosubscripts precede keyword specifiers.
* ``ocean%grid(i,j)%temperature(k+1)``: attach each list to its own
  part in one flat chain (R911–R912). The component node points to the
  first ``%``; subsequent separators precede each later part. The final
  list in ``obj%f(i)`` can supply actual arguments to a type-bound call
  (R1520–R1522). Resolve ``f`` in the context of the preceding parts.
  A further list as in ``obj%names(i)(j:k)`` applies to the entire
  preceding designator.
* ``(1,2)`` can be a complex literal (R718). In ``[(f(i), i=1,n)]``,
  the inner parentheses delimit an implied DO in an array constructor
  (R777). Neither pair denotes ordinary expression grouping.
* A conditional expression (R1002) owns its parentheses. A
  ``conditional`` node has alternating condition and value children,
  followed by the fallback value. Its token is the first ``?``.
  Nested conditionals remain separate nodes; an additional pair of
  parentheses around a conditional produces a ``group`` as usual.
  Conditional arguments (R1526–R1528) can have ``absent`` children
  for ``.NIL.``. Checking whether the dummy is optional requires an
  interface and is outside the expression reader.

Frontend and first checks
-------------------------

Call ``read_expression(view, region%tokens, tree)`` from ``expressions``
with a reusable ``expression_tree`` per worker. On success, traverse
``tree%nodes`` from ``tree%root`` using the ``child`` and ``next``
indices (zero ends a list). Node indices expire on the next read.
Pass ``argument=.true.`` for a CALL argument region to allow an absent
alternative at its root. Nested argument lists supply their own context.
``expression_bindings::bind_references`` uses local declarations and an
optional matching project map to populate either ``bindings=`` (full
records) or ``kinds=`` (integer categories). Supply exactly one array
with space for ``tree%count`` entries.
The tree stays read-only. Each node records its kind,
inclusive semantic token range and any operator token. Keep list order
and refer back to the view for spellings and provenance. Two occurrences
from a macro can share a physical range. Never use that range as a node
identity or infer permission to edit from it.

The reader must consume the entire region before reporting success. On
unsupported syntax, unbalanced delimiters or excessive nesting it discards
the tentative tree and sets ``tree%root`` and ``tree%count`` to zero.
Ordinary indexing is independent of the parser.

Before migrating ``real-addition-parentheses``, compare the new reader
with ``check_additions`` in ``src/diagnostics/diagnostics.f90`` on MOM6 and the
LFortran integration tests. The current diagnostic scans whole statements;
switching to regions alone could silently lose findings. Track missing
regions, unsupported expressions and unresolved bindings separately.
Verify that spacing-only edits preserve tree structure and token spellings
even when byte offsets move.

Grammar survey
--------------

The first type pass uses ``expression_types:infer_types`` after a
successful read. Its reusable array of facts has the same indices and
lifetime as the tree. The reader can recognize syntax without these
facts. For example, ``axes(i)%dimid`` has a component path even if the
declaration of ``axes`` is unavailable.

``expression_types`` walks the tree, manages index scopes and looks
up declarations. ``expression_results`` combines the facts already
known about children. Its rules for operators, array sections, complex
literals, constructors and conditional expressions can be tested without
a project. Elemental functions and MIN/MAX share a rank check: a scalar
can expand to the known array rank, while two different array ranks
conflict. Equal ranks alone do not establish equal extents.

Scopes inside expressions
~~~~~~~~~~~~~~~~~~~~~~~~~

J3/24-007 §19.4 distinguishes statement entities from construct entities.
In this array constructor (R782–R784), the first ``i`` refers to the
enclosing variable. The ``i`` in ``i**2`` refers to the statement entity
introduced by the control to its right::

    integer(8) :: i
    x = [i, (i**2, i=1,n)]

The index is a distinct scalar. It inherits the enclosing integer kind
here; ``integer(4) :: i=1,n`` instead specifies its own kind. If the
implicit typing rules would be needed, Flint leaves the kind unknown.
The type pass enters the control before visiting the value list and
leaves it after the bounds. In ``[((i+j, i=1,j), j=1,n)]`` the inner
upper bound refers to the outer control. Component names in ``a%i`` are
looked up in the component's type even inside an implied DO over ``i``.

An I/O implied DO (R1218–R1220) uses an ordinary DO variable. A DATA
implied DO introduces a statement entity but its objects and values
obey DATA syntax. The `statement region inquiry <grammar.rst#data-and-i-o>`_
handles both forms separately from array constructors.

Where extensions belong
~~~~~~~~~~~~~~~~~~~~~~~

These observations come from the configured MOM6 and LFortran sample
trees used during development. Statement counts below use the leading
source words of active statements; macro calls and single-line IF actions
can hide further examples. They measure the sample mix, not conformance.

* **Statement regions.** MOM6 had 1,601 unsupported statements beginning
  with ALLOCATE, 608 with DEALLOCATE and 155 with SELECT CASE. Shape
  bounds, CASE ranges (R1148), and single-line WHERE masks (R1042)
  can reuse the expression reader. Preserve the difference between an
  allocation object, a bound, a status variable and a value expression.
* **Expression grammar.** Of 281 unread regions in the LFortran samples,
  132 contained ``?``. The reader now handles conditional expressions
  and arguments as described above.
  Character literal substrings such as ``"abcdef"(i:)`` now use a
  reference with a single range. A stride is invalid here.
* **Names spanning statements.** The samples contained 2,264 unsupported
  DO CONCURRENT headers, 447 ASSOCIATE headers, 553 SELECT TYPE headers
  and 162 SELECT RANK headers. Concurrent controls and locality clauses
  (R1125–R1130) introduce names. Since the survey, ASSOCIATE
  (R1103–R1106) has gained selector regions and links from body uses to
  the associated names. The frontend infers all selectors in the
  enclosing environment before exposing any names from that header.
  SELECT TYPE and SELECT RANK narrow facts in individual branches. Use
  construct and guard boundaries, leaving the original declaration
  unchanged. See ``MOM_EOS.F90:1782`` for a SELECT TYPE example.
* **Declaration and binding evidence.** Separate DIMENSION statements,
  function result specifications, statement functions (R1547), type
  parameters, inherited components and generic interfaces can all change
  the interpretation of an already parsed tree. In particular,
  ``f(i)=...`` in a specification part can define a statement function.
  Resolving that ambiguity requires context beyond the assignment tokens.

The `concurrent header inquiry <grammar.rst#concurrent-headers>`_ now
describes the shared grammar of DO CONCURRENT and FORALL, including
the index scopes of single-line and construct forms.
