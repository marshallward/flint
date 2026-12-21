Releasing Flint
===============

For a joint release, use one Git tag for the native tool and the Python
package. Publish the GitHub release first and upload to PyPI last.
**PyPI will not accept a replacement file with a previously used filename,
even after deletion.**

Run the examples in Bash from the repository root. Substitute the release
version and your Git remote. You will need the `native build tools
<cli.rst#standalone-fortran-cli>`_, Python 3.10 or newer, ``build``,
``twine``, ``docutils`` and an authenticated GitHub CLI (``gh``).

.. code:: sh

    version=0.1.0
    tag="v$version"
    remote=marshall
    repo=marshallward/flint
    git remote -v

If you have already pushed the tag and checked both Python distributions,
resume at `3. Verify the distributions`_. Keep the files you tested.

1. Prepare the release commit
-----------------------------

* Check the `PyPI release history <https://pypi.org/project/flint/#history>`_
  and ``git tag --list "$tag"``. Choose an unused version.
* Set ``VERSION`` and ``__version__`` in ``python/flint/__init__.py`` to
  the same version, without the ``v`` prefix or a development suffix.
  Setuptools reads the Python version from this module.
* Date the release in ``CHANGELOG.rst``. Review both READMEs, especially
  upgrade instructions. ``python/README.rst`` supplies the PyPI description.

.. code:: sh

    make -j4 check-all
    ./build/flint --version
    git status --short
    git add VERSION CHANGELOG.rst python/flint/__init__.py
    git diff --cached

Stage any additional release edits explicitly. Review the complete staged
diff, then commit and push::

    git commit -m "Release Flint $version"
    git push "$remote" main
    gh run list --repo "$repo" --workflow testing.yaml --commit "$(git rev-parse HEAD)"

Wait for the Flint workflow to pass on that exact commit before tagging.

2. Tag and build from clean sources
-----------------------------------

An annotated tag identifies the release commit. Pushing it makes the
source available on GitHub. The release page is a separate step.

.. code:: sh

    git tag -a "$tag" -m "Flint $version"
    git push "$remote" "refs/tags/$tag"
    git rev-parse "$tag^{commit}"
    git ls-remote "$remote" "refs/tags/$tag^{}"

Confirm that the two commit IDs match and that the tag's CI run passes.
Build from the tag in a fresh directory so untracked files, old build
products and local changes cannot enter the release::

    work=$(mktemp -d)
    echo "$work"
    git archive --format=tar -o "$work/source.tar" "$tag"
    tar -xf "$work/source.tar" -C "$work"
    make -C "$work" -j4 check
    make -C "$work" install PREFIX=/usr DESTDIR="$work/stage"
    "$work/stage/usr/bin/flint" --version
    "$work/stage/usr/bin/flint" callers area "$work/tests/fixtures"
    python -m build "$work/python"
    dist="$work/python/dist"

The installed executable should report the release version without a Git
suffix. Keep the working directory until both publications are verified.

3. Verify the distributions
----------------------------

If you already built with ``python -m build python`` in the checkout,
set ``dist="$PWD/python/dist"`` instead. Confirm that those files came
from the release commit. Older checkouts may have a separate ``dist/``
at the repository root. **Never upload a wildcard from that directory.**

.. code:: sh

    wheel="$dist/flint-$version-py3-none-any.whl"
    sdist="$dist/flint-$version.tar.gz"
    ls -l "$dist"
    python -m twine check --strict "$wheel" "$sdist"
    sha256sum "$wheel" "$sdist"

Both checks must pass. Test the exact wheel in a fresh environment
outside the checkout::

    smoke=$(mktemp -d)
    python -m venv "$smoke/venv"
    "$smoke/venv/bin/python" -m pip install "$wheel"
    (
        cd "$smoke" || exit 1
        venv/bin/python -c 'import flint; print(flint.__version__)'
        venv/bin/flint-py --version
        venv/bin/python -m flint --version
        venv/bin/flint-py format --explain operator-spacing
    )

Check all three version strings and the rule explanation. If any check
fails, stop before publishing. Keep the checksums for comparison with
PyPI. Rebuilding can change the file hashes.

4. Publish the GitHub release
-----------------------------

The release page gives readers a description, upgrade instructions and
links to the tag's automatically generated ZIP and tar archives. For a
source-only release, there are no binaries to attach.

Open `New release <https://github.com/marshallward/flint/releases/new>`_,
select the **existing tag**, enter ``Flint 0.1.0`` with the appropriate
version, review the notes and click **Publish release**.

Alternatively, write the notes in Markdown for GitHub, then run::

    gh release create "$tag" --repo "$repo" --verify-tag \
        --title "Flint $version" --notes-file release-notes.md
    gh release view "$tag" --repo "$repo" --web

Check the tag, download links and installation instructions. Release
notes can be edited later without moving the tag.

5. Upload to PyPI
------------------

Check the project name (``flint``), version and both filenames one last
time. Upload the same two files you verified::

    python -m twine upload --repository-url https://upload.pypi.org/legacy/ \
        "$wheel" "$sdist"

For token authentication, use ``__token__`` if prompted for a username
and paste the complete `PyPI API token <https://pypi.org/manage/account/token/>`_
including ``pypi-`` at the password prompt. Prefer a token scoped to
``flint``. Keep it out of commands, logs and Git. Twine computes the
file hashes automatically.

On the `PyPI project page <https://pypi.org/project/flint/>`_, check the
version, rendered README and both downloads. Compare their SHA-256 hashes
with the local values.

**If the upload stops partway through**, check which files PyPI accepted.
If the uploaded file matches, retry only the missing file by its exact
path. If an accepted file is wrong, prepare a new patch release with a
new version and tag. Consider yanking the broken release.

6. Resume development
----------------------

After verifying both releases, start a new ``Unreleased`` changelog
section. Set the next development versions in a separate commit, for
example ``0.2.0-dev`` in ``VERSION`` and ``0.2.0.dev0`` in Python.
Leave the published tag pointing to the release commit.
