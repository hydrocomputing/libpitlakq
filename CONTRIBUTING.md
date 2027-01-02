# Contributing to libpitlakq

## Development

This project uses [Pixi](https://pixi.sh). Run `pixi run setup` once per clone
to activate the pre-commit hook.

| Task | Purpose |
| --- | --- |
| `pixi run test` | Compile the Fortran code and run all tests |
| `pixi run lint` | Check code and formatting |
| `pixi run format` | Fix and format the code |
| `pixi run pylint` | Occasional checks that Ruff lacks |
| `pixi run build-conda` | Build the conda packages for this platform |
| `pixi run build-sdist` | Build the source archive |
| `pixi run release-check` | Check that a release may start |
| `pixi run release` | Download, check, tag and upload a release |
| `pixi run github-release` | Publish the release on GitHub |

`pixi run -e test-py311 test` runs the tests on Python 3.11. Pixi needs a local disk.
It cannot create its environments on a folder shared with a virtual machine.

GitHub Actions has these workflows:

| Workflow | Starts | Purpose |
| --- | --- | --- |
| CI | pull requests, `main` | Linux and Windows with Python 3.11 and 3.15 |
| macOS | pull requests, `main` | The same on an ARM Mac |
| Packages | by hand, and for pull requests that change the packaging | All packages of a release |
| Reference results | by hand | New reference results |
| Compare compilers | by hand | Differences to the reference results with gfortran and ifx on Linux |
| Test conda-forge | by hand | The reference models with the packages that conda-forge has built |

## Reference models

The tests run two PITLAKQ models with the compiled code and compare the results with
those of libpitlakq 0.2.1 in `tests/reference/results`. The allowed differences are in
`tests/reference/tolerances.toml`. Terms are defined in `GLOSSARY.md`.

All platforms use the same PHREEQC version. `scripts/build_phreeqc.py` compiles it from
the source of the USGS. ARM Macs use the compiled program in `resources`. If you change
the version, replace both and renew the reference results.

To renew the reference results, start the workflow "Reference results", download its
artifact, and copy the files to `tests/reference/results`. Do this only if a model, its
input, or PHREEQC changes, never to make a failing test pass.

## Add a Python version

Change the version in `requires-python` if needed, and add the new one to:

* the test environments and `tool.cibuildwheel` in `pyproject.toml`
* `recipe/variants.yaml`
* `.github/workflows/ci.yml`, `macos.yml`, and `packages.yml`
* `.github/workflows/conda-forge.yml`, once conda-forge builds for it
* `PYTHONS` in `scripts/release.py` and `tests/test_release.py`

## Changes

Describe changes that users will notice at the top of `CHANGELOG.md`, below a heading
with the next version, for example `## 1.2.0`.

## Releasing

GitHub Actions builds the packages, but only your computer can publish them. Release
from an up-to-date `main` without uncommitted or untracked files:

1. Change the version in `pyproject.toml`, make sure that `CHANGELOG.md` starts with it,
   commit, and push.
2. Start the workflow "Packages" for `main` on GitHub and wait until it has passed.
3. Run `pixi run release-check`. It changes nothing.
4. Run `pixi run release`. It downloads the packages that were built from exactly this
   commit, checks them, creates the tag, and uploads them.
5. Push the tag.
6. Run `pixi run github-release`. It publishes the release on GitHub with the changes from
   `CHANGELOG.md`. You can edit the text there afterwards.

`uv` needs a token for PyPI in the environment variable `UV_PUBLISH_TOKEN`, and
`rattler-build` one for anaconda.org in `ANACONDA_API_KEY`. Log in to GitHub once with
`pixi run -e build gh auth login`.

If `release` stops before it creates the tag, fix the cause and start it again. If an
upload fails, do not start it again but repeat the upload with `pixi run upload-pypi` or
`pixi run upload-conda`.

If GitHub has no Intel Mac, the release only shows a warning. You can add the missing
conda packages later. Check out the tag on an Intel Mac, set `ANACONDA_API_KEY`, and run:

```sh
pixi run build-conda
pixi run -e conda rattler-build upload anaconda --owner hydrocomputing \
    --skip-existing dist/conda/osx-64/*.conda
```

conda-forge builds its own packages after the release and only checks that they can be
imported. When it has the new version, start the workflow "Test conda-forge" with this
version. Rebuilds of the same version do not need it.

An uploaded version cannot be replaced. Yank it and correct the mistake with a new
version. Never move a tag.
