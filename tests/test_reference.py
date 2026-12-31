"""Check the compiled code with models whose results are known."""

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
PHREEQC = {"win32": "phreeqc2win.exe", "darwin": "phreeqc2mac"}


def phreeqc_starts(directory):
    """Tell whether this machine can run the PHREEQC program of PITLAKQ."""
    name = PHREEQC.get(sys.platform, "phreeqc2linux")
    program = directory / name
    package = Path(find_spec("pitlakq").origin).parent
    shutil.copy(package / "resources" / name, program)
    program.chmod(0o755)
    try:
        subprocess.run(
            [program], cwd=directory, input=b"", capture_output=True, timeout=20
        )
    except subprocess.TimeoutExpired:
        return True
    except OSError:
        return False
    return True


@pytest.mark.parametrize("name", ["hydrodynamics", "water_quality"])
def test_reference_model(name, tmp_path):
    if not find_spec("pitlakq"):
        pytest.skip("pitlakq is not installed")
    if name == "water_quality" and not phreeqc_starts(tmp_path):
        pytest.skip("PHREEQC cannot start on this machine")
    output = run_model(name, tmp_path)
    results = RESULTS / f"{name}.nc"
    if not results.exists():
        pytest.skip("the model ran, but there are no reference results yet")
    try:
        print(compare(output, results, TOLERANCES[name]))
    except NoToleranceError as error:
        pytest.skip(str(error))
