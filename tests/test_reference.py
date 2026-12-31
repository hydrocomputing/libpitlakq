"""Check the compiled code with models whose results are known."""

import tomllib

import pytest
from model_run import MODELS, RESULTS, compare, run_model

TOLERANCES = tomllib.loads(
    (MODELS.parent / "tolerances.toml").read_text(encoding="utf-8")
)


@pytest.mark.parametrize("name", ["hydrodynamics", "water_quality"])
def test_reference_model(name, tmp_path):
    output = run_model(name, tmp_path)
    print(compare(output, RESULTS / f"{name}.nc", TOLERANCES[name]))
