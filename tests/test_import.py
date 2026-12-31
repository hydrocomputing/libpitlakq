import importlib.metadata
import os
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor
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
    environment = os.environ | {"PATH": f"{system / 'System32'};{system}"}

    def import_library(_: int) -> subprocess.CompletedProcess:
        return subprocess.run(
            [sys.executable, "-c", "from libpitlakq import w2_fortran"],
            env=environment,
            capture_output=True,
            text=True,
        )

    # A single import can succeed by chance. Several at a time fail more often.
    with ThreadPoolExecutor(4) as executor:
        results = list(executor.map(import_library, range(40)))
    failed = [result for result in results if result.returncode]
    assert not failed, f"{len(failed)} failed: {failed[0].stderr}"


@pytest.mark.skipif(sys.platform != "win32", reason="only Windows uses ifx")
def test_compiled_with_ifx():
    from libpitlakq import w2_fortran

    assert b"libifcoremd.dll" in Path(w2_fortran.__file__).read_bytes().lower()
