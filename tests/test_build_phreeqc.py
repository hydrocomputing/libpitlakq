import pytest
from build_phreeqc import check_archive


def test_changed_archive_is_refused(tmp_path):
    archive = tmp_path / "phreeqc.tar.gz"
    archive.write_bytes(b"something else")
    with pytest.raises(SystemExit, match="checksum"):
        check_archive(archive)
