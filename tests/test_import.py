import importlib.metadata
import os
import subprocess
import sys
from pathlib import Path

import pytest


def test_public_routines():
    from libpitlakq import w2_fortran

    for name in [
        "readinput",
        "hydrodynamics",
        "cleanup",
        "close_files",
        "allocate_main",
        "deallocate_main",
        "set_pointers",
    ]:
        assert callable(getattr(w2_fortran, name))
    assert hasattr(w2_fortran, "shared_data")


def test_uses_installed_package():
    import libpitlakq
    from libpitlakq import w2_fortran

    assert Path(w2_fortran.__file__).parent in map(Path, libpitlakq.__path__)
    assert libpitlakq.__version__ == importlib.metadata.version("libpitlakq")


# Tells which DLL is missing, because the message of Windows does not.
IMPORT = """
try:
    from libpitlakq import w2_fortran
except ImportError as error:
    # Imported only now, because it could hide the problem.
    import ctypes, os, sys
    from libpitlakq import _find_intel_runtime
    directory = _find_intel_runtime()
    print(error, directory, sorted(p.name for p in directory.glob("*.dll")))
    print(sys.prefix, sys.base_prefix, os.environ["PATH"])
    for name in ["vcruntime140", "libmmd", "svml_dispmd", "libifcoremd"]:
        for flags in [0x1000, 0x1100]:
            try:
                path = directory / f"{name}.dll" if flags == 0x1100 else f"{name}.dll"
                print(name, hex(flags), ctypes.WinDLL(str(path), winmode=flags))
            except OSError as missing:
                print(name, hex(flags), missing)
    sys.exit(1)
"""


@pytest.mark.skipif(sys.platform != "win32", reason="only Windows needs Intel's DLLs")
def test_import_without_compiler_on_path():
    system = Path(os.environ["SYSTEMROOT"])
    environment = os.environ | {"PATH": f"{system / 'System32'};{system}"}
    # The import has failed on some machines only, so try it more than once.
    results = [
        subprocess.run(
            [sys.executable, "-c", IMPORT],
            env=environment,
            capture_output=True,
            text=True,
        )
        for _ in range(20)
    ]
    failed = [result for result in results if result.returncode]
    assert not failed, f"{len(failed)} failed: {failed[0].stdout}{failed[0].stderr}"


@pytest.mark.skipif(sys.platform != "win32", reason="only Windows uses ifx")
def test_compiled_with_ifx():
    from libpitlakq import w2_fortran

    assert b"libifcoremd.dll" in Path(w2_fortran.__file__).read_bytes().lower()
