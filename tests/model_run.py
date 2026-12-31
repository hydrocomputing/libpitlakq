"""Run a reference model with PITLAKQ and compare its results."""

import os
import platform
import shutil
import subprocess
import sys
from importlib.util import find_spec
from pathlib import Path

import netCDF4
import numpy as np
from build_phreeqc import PROGRAM

MODELS = Path(__file__).parent / "reference" / "models"
RESULTS = MODELS.parent / "results"

# Same version as `build_phreeqc.py`, so that ARM Macs do not need to compile it
ARM_MAC_PHREEQC = Path(__file__).resolve().parents[1] / "resources" / "phreeqc"

RUN = """
import sys
from pitlakq.metamodel.configuration.getconfig import get_config
from pitlakq.metamodel.running.run_pitlakq import run
name, phreeqc = sys.argv[1:]
get_config(name).phreeqc_exe_original = phreeqc
run(name)
"""


def find_phreeqc() -> Path:
    """Return the PHREEQC program for this machine."""
    if sys.platform == "darwin" and platform.machine() == "arm64":
        return ARM_MAC_PHREEQC
    return PROGRAM


class NoToleranceError(Exception):
    """A variable has no approved tolerance, so it can neither pass nor fail."""


def run_model(name: str, work_dir: Path) -> Path:
    """Run a reference model and return the path of its results.

    All platforms use the same PHREEQC version, not the programs of PITLAKQ.
    """
    package = Path(find_spec("pitlakq").origin).parent
    shutil.copytree(MODELS / name, work_dir / "models" / name)
    (work_dir / "RAM").mkdir()
    paths = {
        "model_path": work_dir / "models",
        "ram_path": work_dir / "RAM",
        "resources_path": package / "resources",
        "template_path": package / "templates",
    }
    config = "".join(f"{key}: '{path}'\n" for key, path in paths.items())
    (work_dir / ".pitlakq").write_text(config, encoding="utf-8")
    # PITLAKQ keeps its configuration in a global variable.
    result = subprocess.run(
        [sys.executable, "-c", RUN, name, str(find_phreeqc())],
        cwd=work_dir,
        env=os.environ | {"PITLAKQHOME": str(work_dir), "PYTHONUTF8": "1"},
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        encoding="utf-8",
        errors="replace",
    )
    assert result.returncode == 0, f"{name} failed:\n{result.stdout[-5000:]}"
    return work_dir / "models" / name / "output" / "w2" / "out.nc"


def read_variables(path: Path) -> dict[str, np.ndarray]:
    """Return the values of all variables."""
    with netCDF4.Dataset(path) as data:
        data.set_auto_mask(False)
        return {name: variable[:] for name, variable in data.variables.items()}


def compare(
    actual: Path, expected: Path, tolerances: dict[str, float]
) -> dict[str, float]:
    """Return the largest absolute difference of each expected variable."""
    found = read_variables(actual)
    differences = {}
    for name, values in read_variables(expected).items():
        assert name in found, f"{name} is missing"
        shape, expected_shape = found[name].shape, values.shape
        assert shape == expected_shape, (
            f"{name} has the shape {shape}, not {expected_shape}"
        )
        assert np.isfinite(found[name]).all(), f"{name} has invalid values"
        differences[name] = float(np.abs(found[name] - values).max())
    too_large = {
        name: difference
        for name, difference in differences.items()
        if difference > tolerances.get(name, np.inf)
    }
    assert not too_large, f"differences above the tolerance: {too_large}"
    if missing := {n: d for n, d in differences.items() if n not in tolerances}:
        raise NoToleranceError(f"no approved tolerance for the differences {missing}")
    return differences


def save_results(output: Path, target: Path, names: list[str], origin: str) -> None:
    """Save some variables of a model run as compressed reference results."""
    with netCDF4.Dataset(output) as source, netCDF4.Dataset(target, "w") as results:
        source.set_auto_mask(False)
        unknown = [name for name in names if name not in source.variables]
        assert not unknown, f"no variables {unknown}, only {sorted(source.variables)}"
        results.origin = origin
        for name in names:
            variable = source.variables[name]
            for dimension in variable.dimensions:
                if dimension not in results.dimensions:
                    size = source.dimensions[dimension].size
                    results.createDimension(dimension, size)
            results.createVariable(
                name,
                variable.dtype,
                variable.dimensions,
                zlib=True,
                complevel=9,
                significant_digits=8,
            )[:] = variable[:]
