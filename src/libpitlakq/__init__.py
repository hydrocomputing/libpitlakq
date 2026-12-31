"""Compiled Fortran code of CE-QUAL-W2 for PITLAKQ"""

import os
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


if sys.platform == "win32":
    # Windows does not search the directories of other packages for DLLs.
    os.add_dll_directory(str(_find_intel_runtime()))
