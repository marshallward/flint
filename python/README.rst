Flint for Python
================

The Python implementation of `Flint <https://github.com/marshallward/flint>`_
provides a Fortran parser and the ``flint-py`` command for formatting
checks, statement classification and reference documentation.

**Upgrading from 0.0.1:** The Python command has moved from ``flint``
to ``flint-py``. Update scripts to use ``flint-py`` or ``python -m flint``.
The library still uses ``import flint``. The ``flint`` command now belongs
to the separately installed native executable.

From the repository root, with Python 3.10 or newer::

    python -m pip install ./python
    flint-py --help
    python -m flint --help

For example, list the named modules in a source tree::

    import flint

    for module in flint.parse("src").modules:
        if module.name:
            print(module.name)

See the `Python guide <https://github.com/marshallward/flint/blob/HEAD/python/docs/guide.rst>`_
for the API and examples. The standalone ``flint`` executable is built
separately with GNU Make from the repository root.
