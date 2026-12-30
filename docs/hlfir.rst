Lowering a numerical kernel to HLFIR
====================================

``examples/hlfir.f90`` is an independent client of Flint's native
frontend library. It reads one subroutine and prints textual MLIR
using Flang's HLFIR and FIR dialects. The example is optional.
Building Flint or running ``make check-all`` requires no LLVM tools.

Reproduce the experiment
------------------------

Use x86-64 Linux, GNU Fortran, Python 3, and matching ``fir-opt`` and
``flang`` from LLVM 21.1.8, including ``libflang_rt.runtime.a``
(``libflang-21-dev`` on Debian). The dialect syntax and ``-fc1`` interface
can change between LLVM versions. In the repository root::

    make -j4 build/hlfir
    build/hlfir tests/hlfir/axpy.f90 > build/axpy.mlir
    fir-opt build/axpy.mlir -o /dev/null
    flang -fc1 -x mlir -O3 -vectorize-loops -Rpass=loop-vectorize \
        -emit-obj build/axpy.mlir -o build/axpy.o
    objdump -d build/axpy.o
    make check-hlfir

``FLANG``, ``FIR_OPT`` and ``GFORTRAN`` can specify individual executable
paths for the test. Flang compiles only Flint's MLIR and links the
objects with the Flang and GNU runtimes. The ordinary Flang driver
may treat a ``.mlir`` file as a linker
input; the explicit frontend invocation above selects MLIR parsing.

The test builds a caller with GNU Fortran and links it twice: once with
GNU-compiled kernels and separately with objects produced from Flint's
output. It checks scalar integer and real results, array updates, input
preservation and guard elements. Array lengths range from -2 through
257 to include zero trips and vector tails. Data are exactly representable
binary fractions. The caller checks intermediate results and writes
the final array bit patterns for comparison at both optimization levels.
Negative cases must fail without printing a partial module.

Scope
-----

Start with valid free-form Fortran. Flint's semantic inquiries can
return incomplete evidence and the example does not diagnose all
invalid Fortran. Keep inputs inside this deliberately small subset:

* One external subroutine with a simple argument list, ``implicit none``
  and an explicit ``intent`` on each dummy. Use default integer or real
  (both 32 bits here), passed by reference. No kind switches.
* Straight-line scalar or whole-array assignments or one ``do i=1,n`` enclosing
  assignments. The only local is the integer loop counter. The upper
  bound is an integer input scalar. Each array dummy has explicit
  shape ``(n)`` and each element reference uses ``(i)``. Whole-array
  expressions require the same bound dummy on all operands and the
  destination. Scalar expansion is unsupported.
* Same-type operands and destinations, parentheses, addition,
  subtraction and multiplication. Reads of ``intent(out)`` are
  rejected even after assignment.
* No calls, conversions, general literals, sections, derived types,
  pointers, allocatables, preprocessing or directives. The example
  conservatively rejects ``#`` and ``$`` even in comments.

How the handoff works
---------------------

The example uses the statement index and declaration spans to build a
table in dummy argument order. It uses declaration tokens from Flint's
expression bindings to select storage and checks inferred categories,
kinds and ranks before emitting arithmetic. The emitter assumes the
Flang external procedure convention for this target. Scalar dummies
are declared first so array extents may refer to later arguments.

``hlfir.declare`` attaches Fortran attributes and shape to each
argument. Array extents are clamped at zero. ``fir.do_loop`` supplies
the one-based induction value directly because the local counter has
no other uses. ``hlfir.designate`` selects an element, ``fir.load``
reads it and ``hlfir.assign`` stores the result. Flint leaves the
explicit loop ordered and sets no fast-math flags.

For ``y = x + y`` in ``tests/hlfir/array_sum.f90``, Flint emits an
``hlfir.elemental`` expression, ``hlfir.assign`` and ``hlfir.destroy``.
The elemental region only reads same-index inputs, so its elements can
be evaluated in any order. There is no explicit loop in this module.
Flang decides how to materialize the expression.

Results on x86-64 Linux
-----------------------

With Debian Flang 21.1.8 and GNU Fortran 16.2.1, all five kernels
matched the reference at ``-O0`` and ``-O3``. At ``-O0`` the array
sum object referenced ``_FortranAAssign``. At ``-O3 -vectorize-loops``
it had no undefined symbols and contained packed and scalar adds.
LLVM reported vector width four and interleave count two for the array
sum, AXPY and the subtraction loop. With ``-fc1``, ``-O3`` alone
produced scalar AXPY code in this experiment.

This demonstrates a handoff for explicit-shape kernels. It does not
establish a general Fortran ABI, general array expression lowering,
descriptor interoperability for assumed-shape arguments, or a speedup.
See the `Flang HLFIR design
<https://github.com/llvm/llvm-project/blob/llvmorg-21.1.8/flang/docs/HighLevelFIR.md>`_.
