import importlib.metadata
from pathlib import Path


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
