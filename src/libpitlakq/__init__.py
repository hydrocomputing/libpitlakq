"""Compiled Fortran code of CE-QUAL-W2 for PITLAKQ"""

import ctypes
import sys
from importlib.metadata import PackageNotFoundError, files, version
from pathlib import Path

__version__ = version("libpitlakq")


def _find_intel_runtime() -> Path:
    """Return the directory with the DLLs of the Intel Fortran runtime."""
    try:
        for file in files("intel-fortran-rt") or []:
            if file.name == "libifcoremd.dll":
                return Path(file.locate()).resolve().parent
    except PackageNotFoundError:
        # The conda package has no metadata for Python.
        pass
    return Path(sys.prefix, "Library", "bin")


# Only builds with ifx have this runtime.
if sys.platform == "win32" and (_find_intel_runtime() / "libifcoremd.dll").exists():
    # Windows does not search the directories of other packages for DLLs. It uses
    # DLLs that are already loaded. `os.add_dll_directory` is not enough: with it,
    # the import of `w2_fortran` fails now and then.
    for _name in ("libmmd.dll", "svml_dispmd.dll", "libifcoremd.dll"):
        ctypes.WinDLL(str(_find_intel_runtime() / _name))
