import netCDF4
import numpy as np
import pytest
from model_run import NoToleranceError, compare, save_results


@pytest.fixture
def make_output(tmp_path):
    def make(name, **variables):
        path = tmp_path / name
        with netCDF4.Dataset(path, "w") as output:
            output.createDimension("time", None)
            for key, values in variables.items():
                output.createVariable(key, "d", ("time",))[:] = np.array(values)
        return path

    return make


def limits(largest, mean):
    return {"t2": {"max": largest, "mean": mean}}


def test_equal_files_pass(make_output):
    actual = make_output("actual.nc", t2=[10.0, 11.0])
    expected = make_output("expected.nc", t2=[10.0, 11.0])
    assert compare(actual, expected, limits(0.0, 0.0)) == limits(0.0, 0.0)


def test_difference_within_tolerance_is_returned(make_output):
    actual = make_output("actual.nc", t2=[10.0, 11.25])
    expected = make_output("expected.nc", t2=[10.0, 11.0])
    assert compare(actual, expected, limits(0.5, 0.2)) == limits(0.25, 0.125)


def test_difference_above_tolerance_fails(make_output):
    actual = make_output("actual.nc", t2=[10.0, 11.25])
    expected = make_output("expected.nc", t2=[10.0, 11.0])
    with pytest.raises(AssertionError, match=r"t2.*0\.25"):
        compare(actual, expected, limits(0.1, 1.0))


def test_mean_difference_above_tolerance_fails(make_output):
    actual = make_output("actual.nc", t2=[10.25, 11.25])
    expected = make_output("expected.nc", t2=[10.0, 11.0])
    with pytest.raises(AssertionError, match=r"t2.*mean.*0\.25"):
        compare(actual, expected, limits(1.0, 0.1))


def test_missing_time_steps_fail(make_output):
    actual = make_output("actual.nc", t2=[10.0])
    expected = make_output("expected.nc", t2=[10.0, 11.0])
    with pytest.raises(AssertionError, match="t2 has the shape"):
        compare(actual, expected, limits(1.0, 1.0))


def test_nan_fails(make_output):
    actual = make_output("actual.nc", t2=[10.0, np.nan])
    expected = make_output("expected.nc", t2=[10.0, 11.0])
    with pytest.raises(AssertionError, match="t2 has invalid values"):
        compare(actual, expected, limits(1.0, 1.0))


def test_missing_variable_fails(make_output):
    actual = make_output("actual.nc", other=[10.0])
    expected = make_output("expected.nc", t2=[10.0])
    with pytest.raises(AssertionError, match="t2 is missing"):
        compare(actual, expected, limits(1.0, 1.0))


def test_variable_without_tolerance_is_reported_not_passed(make_output):
    actual = make_output("actual.nc", t2=[10.25])
    expected = make_output("expected.nc", t2=[10.0])
    with pytest.raises(NoToleranceError, match=r"t2.*0\.25"):
        compare(actual, expected, {})


def test_saved_results_match_their_source(make_output, tmp_path):
    output = make_output("out.nc", t2=[10.123456789, 11.0], other=[1.0, 2.0])
    target = tmp_path / "results.nc"
    save_results(output, target, ["t2"], "somewhere")
    assert compare(output, target, limits(1e-5, 1e-5))["t2"]["max"] < 1e-5
    with netCDF4.Dataset(target) as data:
        assert list(data.variables) == ["t2"]
        assert data.origin == "somewhere"


def test_saving_an_unknown_variable_fails(make_output, tmp_path):
    output = make_output("out.nc", t2=[10.0])
    with pytest.raises(AssertionError, match=r"\['ph'\].*t2"):
        save_results(output, tmp_path / "results.nc", ["ph"], "somewhere")
