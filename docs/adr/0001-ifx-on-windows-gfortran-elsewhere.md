# Compile with ifx on Windows and gfortran elsewhere

Released builds use Intel's `ifx` on Windows and `gfortran` on Linux and macOS.
One compiler everywhere would be simpler, but `gfortran` has caused numerical
problems with some Fortran features on Windows, and `ifx` does not exist for
ARM Macs. On Linux `gfortran` avoids a proprietary runtime.

## Consequences

The Windows packages depend on Intel's `intel-fortran-rt`, which has its own
proprietary license. We depend on it and do not redistribute it.
