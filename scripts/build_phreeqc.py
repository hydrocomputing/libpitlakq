"""Build the PHREEQC program that runs the water quality model in the tests.

The programs that come with PITLAKQ are old and differ between platforms. PHREEQC is
in the public domain: https://www.usgs.gov/software/phreeqc-version-3
"""

import hashlib
import platform
import shutil
import subprocess
import sys
import tarfile
import tempfile
import urllib.request
from pathlib import Path

NAME = "phreeqc-3.8.6-17100"
URL = f"https://water.usgs.gov/water-resources/software/PHREEQC/{NAME}.tar.gz"
SHA256 = "b5c4a6dfea1a6bb6a3436857a50346bb943904a49582714494b4f1b1e54e64e1"
ROOT = Path(__file__).resolve().parents[1]
if sys.platform == "darwin" and platform.machine() == "arm64":
    # Same version, already compiled
    PROGRAM = ROOT / "resources" / "phreeqc"
else:
    PROGRAM = ROOT / "build" / NAME / f"phreeqc{'.exe' * (sys.platform == 'win32')}"


def check_archive(archive: Path) -> None:
    """Stop if the archive is not the expected one."""
    if hashlib.sha256(archive.read_bytes()).hexdigest() != SHA256:
        raise SystemExit(f"{archive.name} has the wrong checksum")


def main() -> None:
    """Download and compile PHREEQC, unless that is already done."""
    if PROGRAM.exists():
        return
    with tempfile.TemporaryDirectory() as directory:
        work = Path(directory)
        archive = work / f"{NAME}.tar.gz"
        with urllib.request.urlopen(URL, timeout=60) as response:
            archive.write_bytes(response.read())
        check_archive(archive)
        with tarfile.open(archive) as files:
            files.extractall(work, filter="data")
        options = ["-G", "Ninja", "-DCMAKE_BUILD_TYPE=Release", "-DBUILD_TESTING=OFF"]
        source, build = str(work / NAME), str(work / "build")
        subprocess.run(["cmake", "-S", source, "-B", build, *options], check=True)
        subprocess.run(["cmake", "--build", build, "--target", "phreeqc"], check=True)
        PROGRAM.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy(work / "build" / PROGRAM.name, PROGRAM)


if __name__ == "__main__":
    main()
