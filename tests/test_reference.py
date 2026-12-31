"""Check the compiled code with models whose results are known."""

import tomllib
from importlib.util import find_spec

import pytest
from model_run import MODELS, RESULTS, NoToleranceError, compare, run_model

TOLERANCES = tomllib.loads(
    (MODELS.parent / "tolerances.toml").read_text(encoding="utf-8")
)


@pytest.mark.parametrize("name", ["hydrodynamics", "water_quality"])
def test_reference_model(name, tmp_path):
    if not find_spec("pitlakq"):
        pytest.skip("pitlakq is not installed")
    output = run_model(name, tmp_path)
    results = RESULTS / f"{name}.nc"
    if not results.exists():
        pytest.skip("the model ran, but there are no reference results yet")
    try:
        print(compare(output, results, TOLERANCES[name]))
    except NoToleranceError as error:
        pytest.skip(str(error))
