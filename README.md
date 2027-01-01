# libpitlakq

The compiled Fortran code of CE-QUAL-W2 for [PITLAKQ](https://www.pitlakq.com), the
pit lake hydrodynamic and water quality model.

You do not need to install this package yourself. PITLAKQ installs it. It is a
separate package because the Fortran code rarely changes, while PITLAKQ changes often.

## Platforms

There are packages for Python 3.11 to 3.15 on Linux (x86-64), Windows (x86-64), and
macOS (ARM). Packages for Macs with an Intel processor may be missing in some versions.

## License

BSD-3-Clause, see `LICENSE`. The original code of CE-QUAL-W2 is in the public domain, see
`NOTICE-CE-QUAL-W2`.

On Windows, the package needs the Intel Fortran runtime. It is installed from Intel's
own package `intel-fortran-rt`, which has its own license.

## Development

See `CONTRIBUTING.md` in the
[repository](https://github.com/hydrocomputing/libpitlakq).
