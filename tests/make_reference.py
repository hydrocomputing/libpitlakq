"""Create the reference results with the trusted libpitlakq 0.2.1.

Use it only through `pixi run make-reference`, which installs that version.
"""

import tempfile
from concurrent.futures import ThreadPoolExecutor
from importlib.metadata import version
from pathlib import Path

from model_run import RESULTS, run_model, save_results

VARIABLES = {
    "hydrodynamics": ["elws", "t2", "rho"],
    "water_quality": ["elws", "t2", "ph", "ca", "fe", "so4", "dox"],
}


def make_reference(name: str) -> None:
    """Run one model and save its results."""
    origin = f"libpitlakq {version('libpitlakq')}, pitlakq {version('pitlakq')}"
    with tempfile.TemporaryDirectory() as directory:
        output = run_model(name, Path(directory))
        save_results(output, RESULTS / f"{name}.nc", VARIABLES[name], origin)


if __name__ == "__main__":
    RESULTS.mkdir(exist_ok=True)
    with ThreadPoolExecutor() as executor:
        list(executor.map(make_reference, VARIABLES))
