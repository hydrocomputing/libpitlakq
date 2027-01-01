# Changelog

## 0.3.1

* The packages contain a notice about the origin of the Fortran code, and the license
  information names the public domain code of CE-QUAL-W2. The compiled code is unchanged.

## 0.3.0

* Packages for Python 3.11 to 3.15 on Linux, Windows, and macOS. Python 3.9 and 3.10
  are no longer supported.
* The Windows packages are compiled with Intel's `ifx` and need `intel-fortran-rt`,
  which is installed automatically.
* The packages declare NumPy as a dependency.
* The packages for Linux contain the Fortran runtime they need.
* Every package is built by GitHub Actions. The wheels are checked by running two
  PITLAKQ models.
* The project moved from GitLab to GitHub.
