"""Temporary experiment: which way to load the Intel runtime is reliable?"""

import os
import subprocess
import sys
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

FIND = """
import importlib.util, os, sys
from pathlib import Path
package = Path(importlib.util.find_spec("libpitlakq").origin).parent
runtime = Path(sys.prefix, "Library", "bin")
library = next(package.glob("w2_fortran*.pyd"))
def load():
    spec = importlib.util.spec_from_file_location("w2_fortran", library)
    spec.loader.exec_module(importlib.util.module_from_spec(spec))
"""
ADD = "os.add_dll_directory(str(runtime))\n"
PRELOAD = """
import ctypes
for name in ["libmmd", "svml_dispmd", "libifcoremd"]:
    ctypes.WinDLL(str(runtime / f"{name}.dll"))
"""
RETRY = """
try:
    load()
except ImportError as first:
    try:
        load()
    except ImportError as second:
        sys.exit(f"twice: {second}")
    sys.exit(f"once: {first}")
"""
VARIANTS = {
    "package as it is": "from libpitlakq import w2_fortran",
    "add directory": FIND + ADD + "load()",
    "add directory, numpy first": "import numpy\n" + FIND + ADD + "load()",
    "add directory, retry": FIND + ADD + RETRY,
    "preload": FIND + PRELOAD + "load()",
    "add directory and preload": FIND + ADD + PRELOAD + "load()",
}
system = Path(os.environ["SYSTEMROOT"])
SHORT = os.environ | {"PATH": f"{system / 'System32'};{system}"}


def attempt(code: str, environment: dict[str, str]) -> str:
    """Return the last line of the error, or `ok`."""
    result = subprocess.run(
        [sys.executable, "-c", code], env=environment, capture_output=True, text=True
    )
    if not result.returncode:
        return "ok"
    return (result.stderr.strip().splitlines() or ["no message"])[-1]


for workers in (1, 4):
    for name, code in VARIANTS.items():
        with ThreadPoolExecutor(workers) as executor:
            found = Counter(executor.map(lambda c: attempt(c, SHORT), [code] * 100))
        print(f"RESULT workers={workers} {name}: {dict(found)}", flush=True)
with ThreadPoolExecutor(4) as executor:
    code = VARIANTS["package as it is"]
    found = Counter(executor.map(lambda c: attempt(c, dict(os.environ)), [code] * 100))
print(f"RESULT workers=4 full PATH, package as it is: {dict(found)}", flush=True)
