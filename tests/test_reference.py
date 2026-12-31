"""Check the compiled code with models whose results are known."""

import os
import tomllib

import pytest
from model_run import MODELS, RESULTS, NoToleranceError, compare, run_model

TOLERANCES = tomllib.loads(
    (MODELS.parent / "tolerances.toml").read_text(encoding="utf-8")
)


@pytest.mark.parametrize("name", ["hydrodynamics", "water_quality"])
def test_reference_model(name, tmp_path):
    output = run_model(name, tmp_path)
    results = RESULTS / f"{name}.nc"
    try:
        print(compare(output, results, TOLERANCES[name]))
    except NoToleranceError as error:
        if os.environ.get("REQUIRE_TOLERANCES"):
            raise
        pytest.skip(str(error))
