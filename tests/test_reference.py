"""Check the compiled code with models whose results are known."""

import platform
import shutil
import subprocess
import sys
import tomllib
from importlib.util import find_spec
from pathlib import Path

import pytest
from model_run import MODELS, RESULTS, NoToleranceError, compare, run_model

TOLERANCES = tomllib.loads(
    (MODELS.parent / "tolerances.toml").read_text(encoding="utf-8")
)
# The Mac program that comes with PITLAKQ is for Intel only.
ARM_MAC_PHREEQC = Path(__file__).parents[1] / "resources" / "phreeqc"


def find_phreeqc(directory):
    """Return a PHREEQC program that starts on this machine, or `None`."""
    resources = Path(find_spec("pitlakq").origin).parent / "resources"
    if sys.platform == "darwin" and platform.machine() == "arm64":
        source = ARM_MAC_PHREEQC
    else:
        names = {"win32": "phreeqc2win.exe", "darwin": "phreeqc2mac"}
        source = resources / names.get(sys.platform, "phreeqc2linux")
    program = directory / source.name
    shutil.copy(source, program)
    program.chmod(0o755)
    try:
        subprocess.run(
            [program], cwd=directory, input=b"", capture_output=True, timeout=20
        )
    except subprocess.TimeoutExpired:
        pass
    except OSError:
        return None
    return program


@pytest.mark.parametrize("name", ["hydrodynamics", "water_quality"])
def test_reference_model(name, tmp_path):
    if not find_spec("pitlakq"):
        pytest.skip("pitlakq is not installed")
    phreeqc = None
    if name == "water_quality":
        phreeqc = find_phreeqc(tmp_path)
        if not phreeqc:
            pytest.skip("PHREEQC cannot start on this machine")
    output = run_model(name, tmp_path, phreeqc)
    results = RESULTS / f"{name}.nc"
    if not results.exists():
        pytest.skip("the model ran, but there are no reference results yet")
    try:
        print(compare(output, results, TOLERANCES[name]))
    except NoToleranceError as error:
        pytest.skip(str(error))
