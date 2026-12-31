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


@pytest.mark.skipif(sys.platform != "win32", reason="only Windows needs Intel's DLLs")
def test_import_without_compiler_on_path():
    system = Path(os.environ["SYSTEMROOT"])
    result = subprocess.run(
        [sys.executable, "-c", "from libpitlakq import w2_fortran"],
        env=os.environ | {"PATH": f"{system / 'System32'};{system}"},
        capture_output=True,
        text=True,
    )
    assert result.returncode == 0, result.stderr


@pytest.mark.skipif(sys.platform != "win32", reason="only Windows uses ifx")
def test_compiled_with_ifx():
    from libpitlakq import w2_fortran

    assert b"libifcoremd.dll" in Path(w2_fortran.__file__).read_bytes().lower()
