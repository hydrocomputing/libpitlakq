"""Temporary experiment: do options of ifx reduce the differences?"""

import json
import os
import platform
import subprocess
import sys
import tempfile
import time
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).parents[1]
OPTIONS = {
    "linux": ("-fp-model=precise", "-no-fma", "-fimf-arch-consistency=true"),
    "win32": ("/fp:precise", "/Qfma-", "/Qimf-arch-consistency:true"),
    # Only for a local test of this script
    "darwin": ("-fno-tree-vectorize", "-fno-inline", "-fno-ivopts"),
}
PRECISE, NO_FMA, CONSISTENT = OPTIONS[sys.platform]
VARIANTS = {
    "default": [],
    "precise": [PRECISE],
    "no-fma": [NO_FMA],
    "precise+no-fma": [PRECISE, NO_FMA],
    "precise+no-fma+consistent": [PRECISE, NO_FMA, CONSISTENT],
}
if sys.platform == "darwin":
    VARIANTS = {name: VARIANTS[name] for name in ("default", "precise+no-fma")}
RUN = """
import sys, json, time
from pathlib import Path
sys.path[:0] = ["tests", "scripts"]
import libpitlakq
from model_run import RESULTS, compare, read_variables, run_model
target, name, work = sys.argv[1:]
assert Path(target) in Path(libpitlakq.__file__).parents, libpitlakq.__file__
start = time.perf_counter()
output = run_model(name, Path(work))
seconds = time.perf_counter() - start
expected = RESULTS / f"{name}.nc"
anything = {"max": float("inf"), "mean": float("inf")}
limits = {variable: anything for variable in read_variables(expected)}
print("JSON" + json.dumps([seconds, compare(output, expected, limits)]))
"""


def install(name: str, options: list[str], target: Path) -> None:
    """Compile with the options and check that the compiler got them."""
    build = ROOT / "build" / f"try-{name}"
    command = [
        *(sys.executable, "-m", "pip", "install", str(ROOT), "--no-deps"),
        *("--no-build-isolation", "--target", str(target), f"-Cbuild-dir={build}"),
    ]
    # Flags in FFLAGS got lost on Windows, so write them into the build file.
    build_file = ROOT / "meson.build"
    original = build_file.read_bytes()
    empty = b"fortran_args = []"
    assert original.count(empty) == 1
    build_file.write_bytes(
        original.replace(empty, f"fortran_args = {options}".encode())
    )
    try:
        result = subprocess.run(command, cwd=ROOT, capture_output=True, text=True)
    finally:
        build_file.write_bytes(original)
    if result.returncode:
        sys.exit(f"{name}: {result.stdout[-6000:]}{result.stderr[-2000:]}")
    commands = json.loads((build / "compile_commands.json").read_text())
    used = next(c["command"] for c in commands if "kinetics.f90" in c["file"])
    arguments = [argument.strip('"') for argument in used.split()]
    missing = [option for option in options if option not in arguments]
    if missing:
        sys.exit(f"{name}: the compiler did not get {missing}: {used}")
    print(f"COMMAND {name}: {used[:1500]}", flush=True)


def run(target: Path, model: str) -> tuple[float, dict]:
    """Return the run time and the differences to the reference results."""
    with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as work:
        result = subprocess.run(
            [sys.executable, "-c", RUN, str(target), model, work],
            cwd=ROOT,
            env=os.environ | {"PYTHONPATH": str(target)},
            capture_output=True,
            text=True,
        )
    lines = [x for x in result.stdout.splitlines() if x.startswith("JSON")]
    if not lines:
        output = result.stdout[-3000:] + result.stderr[-3000:]
        sys.exit(f"{target.name} {model}: {output}")
    return json.loads(lines[0][4:])


print("RESULT processor", platform.processor() or platform.machine(), flush=True)
if sys.platform == "linux":
    lines = Path("/proc/cpuinfo").read_text().splitlines()
    print("RESULT", next(x for x in lines if x.startswith("model name")), flush=True)
started = time.perf_counter()
with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as folder:
    targets = {name: Path(folder).resolve() / name for name in VARIANTS}
    for name, options in VARIANTS.items():
        install(name, options, targets[name])
    jobs = [(m, v) for m in ("hydrodynamics", "water_quality") for v in VARIANTS]
    with ThreadPoolExecutor(3) as executor:
        results = executor.map(lambda job: run(targets[job[1]], job[0]), jobs)
        for (model, variant), (seconds, found) in zip(jobs, results, strict=True):
            values = " ".join(
                f"{k}={v['max']:.3g}/{v['mean']:.3g}" for k, v in found.items()
            )
            print(f"RESULT {model} {variant} {seconds:.0f}s {values}", flush=True)
print(f"RESULT total {time.perf_counter() - started:.0f}s")
