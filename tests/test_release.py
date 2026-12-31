import io
import json
import sys
import tarfile
import zipfile

import pytest
import release
from release import ReleaseError, check_packages, find_run

VERSION = "0.3.0"
PYTHONS = ["311", "312", "313", "314", "315"]
WHEELS = {
    "manylinux_2_28_x86_64": "cpython-{}-x86_64-linux-gnu.so",
    "win_amd64": "cp{}-win_amd64.pyd",
    "macosx_11_0_arm64": "cpython-{}-darwin.so",
    "macosx_11_0_x86_64": "cpython-{}-darwin.so",
}
CONDA = {
    "linux-64": "cpython-{}-x86_64-linux-gnu.so",
    "win-64": "cp{}-win_amd64.pyd",
    "osx-arm64": "cpython-{}-darwin.so",
    "osx-64": "cpython-{}-darwin.so",
}


def make_conda(path, library):
    content = io.BytesIO()
    with tarfile.open(fileobj=content, mode="w:zst") as archive:
        archive.addfile(tarfile.TarInfo(f"site-packages/libpitlakq/{library}"))
    path.parent.mkdir(parents=True, exist_ok=True)
    with zipfile.ZipFile(path, "w") as archive:
        archive.writestr(f"pkg-{path.stem}.tar.zst", content.getvalue())


@pytest.fixture
def packages(tmp_path):
    if sys.version_info < (3, 14):
        pytest.skip("releases run on Python 3.14, which can read conda packages")
    (tmp_path / f"libpitlakq-{VERSION}.tar.gz").touch()
    for python in PYTHONS:
        for platform, suffix in WHEELS.items():
            name = f"libpitlakq-{VERSION}-cp{python}-cp{python}-{platform}.whl"
            with zipfile.ZipFile(tmp_path / name, "w") as wheel:
                wheel.writestr(f"libpitlakq/w2_fortran.{suffix.format(python)}", "")
        for platform, suffix in CONDA.items():
            path = tmp_path / platform / f"libpitlakq-{VERSION}-py{python}h1_0.conda"
            make_conda(path, f"w2_fortran.{suffix.format(python)}")
    return tmp_path


def test_complete_packages_pass(packages):
    assert check_packages(packages, VERSION) == []


def test_missing_windows_wheel_stops(packages):
    next(packages.glob("*cp313-win_amd64.whl")).unlink()
    with pytest.raises(ReleaseError, match=r"wheel for win-64 and Python 3\.13"):
        check_packages(packages, VERSION)


def test_missing_source_archive_stops(packages):
    next(packages.glob("*.tar.gz")).unlink()
    with pytest.raises(ReleaseError, match="source archive"):
        check_packages(packages, VERSION)


def test_missing_intel_mac_only_warns(packages):
    next(packages.glob("*cp313-macosx_11_0_x86_64.whl")).unlink()
    assert check_packages(packages, VERSION) == ["no wheel for osx-64 and Python 3.13"]


def test_wrong_version_stops(packages):
    with pytest.raises(ReleaseError, match=r"not version 0\.4\.0"):
        check_packages(packages, "0.4.0")


def test_library_for_other_python_stops(packages):
    # This mistake was in the published package 0.2.0 for osx-arm64.
    path = next((packages / "osx-arm64").glob("*py312*.conda"))
    make_conda(path, "w2_fortran.cpython-313-darwin.so")
    with pytest.raises(ReleaseError, match=r"py312.*cpython-313"):
        check_packages(packages, VERSION)


def test_successful_run_of_commit_is_found(monkeypatch):
    runs = [{"databaseId": 7, "headSha": "abc"}, {"databaseId": 5, "headSha": "abc"}]
    monkeypatch.setattr(release, "output", lambda *args: json.dumps(runs))
    monkeypatch.setattr(release, "github_repository", lambda: "owner/name")
    assert find_run("abc") == 7


def test_run_of_other_commit_is_ignored(monkeypatch):
    runs = [{"databaseId": 7, "headSha": "other"}]
    monkeypatch.setattr(release, "output", lambda *args: json.dumps(runs))
    monkeypatch.setattr(release, "github_repository", lambda: "owner/name")
    with pytest.raises(ReleaseError, match="no successful run"):
        find_run("abc")


def test_no_successful_run_for_commit_stops(monkeypatch):
    monkeypatch.setattr(release, "output", lambda *args: "[]")
    monkeypatch.setattr(release, "github_repository", lambda: "owner/name")
    with pytest.raises(ReleaseError, match="no successful run"):
        find_run("abc")


def test_run_of_pull_request_is_not_used(monkeypatch):
    # GitHub builds pull requests from a merge with `main`, not from their commit.
    calls = []
    monkeypatch.setattr(release, "output", lambda *args: calls.append(args) or "[]")
    monkeypatch.setattr(release, "github_repository", lambda: "owner/name")
    with pytest.raises(ReleaseError):
        find_run("abc")
    options = calls[0]
    assert options[options.index("--event") + 1] == "workflow_dispatch"


def test_commit_that_is_not_main_stops(monkeypatch):
    monkeypatch.setattr(release, "output", lambda *args: "other")
    monkeypatch.setattr(release, "github_repository", lambda: "owner/name")
    with pytest.raises(ReleaseError, match="not the newest commit of `main`"):
        release.check_main("abc")


def test_newest_commit_of_main_passes(monkeypatch):
    monkeypatch.setattr(release, "output", lambda *args: "abc")
    monkeypatch.setattr(release, "github_repository", lambda: "owner/name")
    release.check_main("abc")


def test_release_check_includes_main(monkeypatch):
    def stop(commit):
        raise ReleaseError(f"checked {commit}")

    monkeypatch.setattr(release, "check_main", stop, raising=False)
    monkeypatch.setattr(release, "git", lambda *args: "abc")
    monkeypatch.setattr(release, "run", lambda *args: None)
    monkeypatch.setattr(release, "find_run", lambda commit: 7)
    for name in ["check_clean", "check_untagged", "check_changelog"]:
        monkeypatch.setattr(release, name, lambda *args: None)
    with pytest.raises(ReleaseError, match="checked abc"):
        release.check_release("v0.3.0")


@pytest.mark.parametrize(
    ("kind", "option"), [("conda", "--skip-existing"), ("pypi", "--check-url")]
)
def test_repeated_upload_skips_existing_files(monkeypatch, tmp_path, kind, option):
    for name in ["libpitlakq-0.3.0.conda", "libpitlakq-0.3.0.whl"]:
        (tmp_path / name).touch()
    calls = []
    monkeypatch.setattr(release, "DIST", tmp_path)
    monkeypatch.setattr(release, "run", lambda *args: calls.append(args))
    release.upload(kind)
    assert option in calls[0]
