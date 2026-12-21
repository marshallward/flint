Flint performance on MOM6
=========================

The Fortran scanner processed all 245 MOM6 source files in **8.27 ms**
using six threads. All 3,038,258 lexeme boundaries matched the Python
scanner. The hybrid implementation built a queryable structural index
in **70.8 ms**. A full native semantic parse has not been measured.

Corpus: 245,114 physical lines, 12,671,730 bytes, under ``samples/mom6/src``.

Scanning preloaded source
-------------------------

.. csv-table::
   :header: Implementation, Threads, Median, Lines/s, vs. Python

   Python,  1, "1,536.6 ms", "160,000",    1x
   Fortran, 1, 42.17 ms,     "5,810,000",  36x
   Fortran, 6, 8.27 ms,      "29,640,000", 186x

Python returns strings for each predecoded line. Fortran scans whole
byte buffers into preallocated offset arrays. These ratios reflect the
representation and algorithm as well as the language and thread count.

Project operations including source reads
------------------------------------------

.. list-table::
   :header-rows: 1

   * - Implementation
     - Threads
     - Median
     - Work completed
   * - Python Flint
     - 1
     - 15,760 ms
     - Full existing project parse, including headers and analysis
   * - Python + Fortran
     - 6
     - 70.8 ms
     - Configured index; 166,828 visible statements, detailed analysis on demand
   * - Standalone Fortran
     - 1
     - 89.5 ms
     - Raw index, all conditional branches
   * - Standalone Fortran
     - 6
     - 21.5 ms
     - Same raw index: 166,937 statements, 2,897 unit headers

The project rows perform different work. Only the two standalone rows
measure the same operation, with a **4.2x** improvement from parallelism.
The hybrid index excludes 141 header statements. Its visible statements
were checked against the Python lexer for source text, starting line,
expanded token values and statement kind, outside the timed runs.

With the hybrid index resident, finding 172 references to ``param_file``
in ``initialize_MOM`` took **3.55 ms**. Generating a rename preview,
including reference lookup, took **21.5 ms**. These timings start from
the selected declaration and use the index's partial binding resolver.

Reproduction
------------

AMD Ryzen 5 2600 (six physical cores), Linux, Python 3.14.10,
GNU Fortran 16.2.1, ``-O3 -fopenmp``. Medians after one warmup, with warm
filesystem cache: three full Python parses, eleven native scans, seven
runs for other operations. CLI timings include process startup but exclude
shell file discovery. Library timings exclude interpreter startup and
compilation. Both configured paths use the dynamic symmetric memory header.

From the repository root with the local MOM6 sample present::

    make cli scanner
    export OMP_NUM_THREADS=6 OMP_DYNAMIC=FALSE
    python tools/compare.py
    python tools/project.py samples/mom6/src -I samples/mom6/config_src/memory/dynamic_symmetric --verify

Documentation generation
------------------------

All three configurations produced **245 byte-identical reStructuredText
pages** (4,389,217 bytes). Times are medians of three separate CLI runs,
including parsing and writing pages, without call graphs or HTML rendering.

.. csv-table::
   :header: Scanner, Workers, Median, Lines/s

   Python,  1, 14.39 s, "17,031"
   Python,  6,  3.86 s, "63,521"
   Fortran, 6,  3.66 s, "66,973"

Most of the improvement came from parallel file extraction. The native
option uses the Fortran scanner, with Python handling statement assembly,
semantic analysis and rendering. It does not use the structural index.

To reproduce the last row, excluding the sample's broken CVmix symlink::

    PYTHONPATH=python python -m flint docs generate --native -j 6 samples/mom6/src \
        --exclude samples/mom6/src/parameterizations/CVmix \
        -I samples/mom6/config_src/memory/dynamic_symmetric -o build/mom6-docs

Omit ``--native`` for Python scanning and omit ``-j 6`` for one worker.
