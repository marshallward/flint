Flint regression projects
=========================

Keep each project in its own directory so unrelated modules cannot
resolve each other's names. Use small, original programs that exercise
several features together. Put malformed input and isolated syntax cases
in the focused tests under ``tests/integration/``.

Stations
--------

Each image computes a daily mean and compares it with the next station
in a ring. ``report.f90`` imports ``daily_mean`` as ``mean``. In
``network.f90`` the first synchronization makes all published values
available and the second protects readers before the next update.

Run the checks and inspect the results from the repository root::

    make check-integration TEST_FLAGS="-p test_corpus.py"
    make benchmark CORPUS_FLAGS="--corpus stations"
    build/flint calls report tests/corpus/stations
    build/flint tag --dependencies --json tests/corpus/stations/network.f90

To check the numerical result with GNU Fortran, run one image::

    mkdir -p build
    gfortran -std=f2018 -fcoarray=single -Jbuild tests/corpus/stations/readings.f90 \
        tests/corpus/stations/network.f90 tests/corpus/stations/report.f90 -o build/stations
    build/stations

Image 1 should report a mean of 12.00 and a difference of 0.00 because
its neighbor is itself.
