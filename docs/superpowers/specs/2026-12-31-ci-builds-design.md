# Build libpitlakq with GitHub Actions

Decided with Mike on 2026-12-31. Background: `tasks/compile_libpitlakq.md` in the
parent directory of this repository. Terms: `GLOSSARY.md`.

## Decisions

| Topic | Decision |
| --- | --- |
| Source | `libpitlakq-old/src/w2` is authoritative. Its Git history is not kept |
| Platforms | Linux x86-64, Windows x86-64, ARM Mac; Intel Mac is best effort |
| Python | 3.11 to 3.15, so 20 builds per release |
| Compilers | `ifx` on Windows, `gfortran` elsewhere (ADR 0001) |
| Compiler comparison | `ifx` against `gfortran` on Linux, started by hand, never blocks |
| Formats | Wheels and source archive on PyPI, conda packages on the channel `hydrocomputing` |
| Wheels | `meson-python` and `cibuildwheel` |
| Conda packages | A `rattler-build` recipe |
| Intel runtime | Dependency on `intel-fortran-rt`; nothing from Intel is bundled |
| Project setup | Generated from the reference project without docs, then adapted |
| Everyday CI | Linux and Windows with Python 3.11 and 3.15; Macs in their own workflow |
| Release run | All 20 builds, started by hand on one commit |
| Release order | Full run passes, then tag, then `pixi run release` downloads exactly these files, checks and uploads them |
| Uploads | Local only; CI has no tokens and cannot publish |
| Next version | 0.3.0 |

## What a build must pass

1. `from libpitlakq import w2_fortran` works. `pitlakq` needs no change.
2. The reference models, run with `pitlakq` 1.7.8 from PyPI, match the reference
   results within a tolerance:
   - `pitlakq_tut` (hydrodynamics) on every platform.
   - `pitlakq_tut_qual` (water quality) where PHREEQC runs. The Mac program is
     for Intel only and needs Rosetta on ARM.
3. If `pitlakq` cannot run on a Python version, the import test is enough,
   provided that the same platform passed the model run on another Python version.
   The workflow must list the skipped test.

The reference results come from the published conda package `libpitlakq` 0.2.1 for
Linux with Python 3.12. The tolerances are set for each variable after measuring the
differences between platforms, and Mike approves them. Until then the comparison
only reports, and no release may be made.

## Not now

conda-forge, Read the Docs, automatic uploads, and changes to the reference project.
After 0.3.0 the GitLab repository becomes read-only with a link to GitHub.
