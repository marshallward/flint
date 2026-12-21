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

Frontend and first checks
-------------------------

Call ``read_expression(view, region%tokens, tree)`` from ``expressions``
with a reusable ``expression_tree`` per worker. On success, traverse
``tree%nodes`` from ``tree%root`` using the ``child`` and ``next``
indices (zero ends a list). Node indices expire on the next read.
``bind_references`` can then annotate references using local declarations
and an optional matching project map. Each node records its kind,
inclusive semantic token range and any operator token. Keep list order
and refer back to the view for spellings and provenance. Two occurrences
from a macro can share a physical range. Never use that range as a node
identity or infer permission to edit from it.

The reader must consume the entire region before reporting success. On
unsupported syntax, unbalanced delimiters or excessive nesting it discards
the tentative tree and sets ``tree%root`` and ``tree%count`` to zero.
Ordinary indexing is independent of the parser.

Before migrating ``real-addition-parentheses``, compare the new reader
with ``check_additions`` in ``src/diagnostics.f90`` on MOM6 and the
LFortran integration tests. The current diagnostic scans whole statements;
switching to regions alone could silently lose findings. Track missing
regions, unsupported expressions and unresolved bindings separately.
Verify that spacing-only edits preserve tree structure and token spellings
even when byte offsets move.
