"""Compare results and runtimes of the reference models for several compilers.

`run` is called with the environment of each compiler and `report` once at the end.
"""

import json
import platform
import shutil
import statistics
import sys
import tempfile
import time
import tomllib
from importlib.metadata import version
from pathlib import Path

import model_run
import numpy as np

NAMES = ("hydrodynamics", "water_quality")
TOLERANCES = tomllib.loads(
    (model_run.MODELS.parent / "tolerances.toml").read_text(encoding="utf-8")
)

# Same as `model_run.RUN`, but measures the time in the Fortran routines
TIMED_RUN = """
import json, os, sys, time
from libpitlakq import w2_fortran
from pitlakq.metamodel.configuration.getconfig import get_config
from pitlakq.metamodel.running.run_pitlakq import run

seconds = {}

def timed(name, routine):
    def call(*args, **kwargs):
        start = time.perf_counter()
        try:
            return routine(*args, **kwargs)
        finally:
            seconds[name] = seconds.get(name, 0) + time.perf_counter() - start
    return call

# All routines that PITLAKQ calls
for name in [
    "readinput", "cleanup", "close_files", "hydrodynamics", "allocate_main",
    "deallocate_main", "set_pointers", "deallocate_pointers", "initvariables",
    "constituentcalculations", "misccalculations",
]:
    setattr(w2_fortran, name, timed(name, getattr(w2_fortran, name)))

name, phreeqc = sys.argv[1:]
get_config(name).phreeqc_exe_original = phreeqc
start = time.perf_counter()
try:
    run(name)
finally:
    # PITLAKQ ends a successful run with `sys.exit()` in another directory.
    total = time.perf_counter() - start
    path = os.path.join(os.environ["PITLAKQHOME"], "seconds.json")
    with open(path, "w", encoding="utf-8") as file:
        json.dump({"total": total, "routines": seconds}, file)
"""


def run(compiler: str, round_number: str, target: Path) -> None:
    """Run both models once and save their results and runtimes."""
    model_run.RUN = TIMED_RUN
    for name in NAMES:
        directory = target / name / compiler
        directory.mkdir(parents=True, exist_ok=True)
        with tempfile.TemporaryDirectory(ignore_cleanup_errors=True) as work:
            output = model_run.run_model(name, Path(work))
            shutil.copy(output, directory / f"{round_number}.nc")
            seconds = json.loads(Path(work, "seconds.json").read_text(encoding="utf-8"))
        seconds["numpy"] = version("numpy")
        (directory / f"{round_number}.json").write_text(json.dumps(seconds))
        fortran = sum(seconds["routines"].values())
        print(
            f"{compiler} {name}: {seconds['total']:.1f} s, Fortran {fortran:.1f} s",
            flush=True,
        )


def differences(actual: Path, expected: Path, names: list[str]) -> dict[str, tuple]:
    """Return the largest and the mean absolute difference of each variable."""
    found, wanted = model_run.read_variables(actual), model_run.read_variables(expected)
    result = {}
    for name in names:
        if found[name].shape != wanted[name].shape:
            result[name] = (np.inf, np.inf)
            continue
        difference = np.abs(found[name].astype(float) - wanted[name])
        # Invalid values must not look like a small difference.
        difference[~np.isfinite(difference)] = np.inf
        result[name] = (float(difference.max()), float(difference.mean()))
    return result


def print_table(header: list[str], rows: list[list[str]]) -> None:
    """Print a table in Markdown."""
    for row in [header, ["---"] * len(header), *rows]:
        print(f"| {' | '.join(row)} |")
    print()


def report_runtimes(compilers: list[Path]) -> None:
    """Print the median and the range of the runtimes."""
    rows = []
    for compiler in compilers:
        runs = [json.loads(path.read_text()) for path in compiler.glob("*.json")]
        totals = [run["total"] for run in runs]
        fortran = [sum(run["routines"].values()) for run in runs]
        rows.append(
            [
                compiler.name,
                str(len(runs)),
                *(
                    f"{statistics.median(values):.2f} "
                    f"({min(values):.2f} to {max(values):.2f})"
                    for values in (fortran, totals)
                ),
            ]
        )
    print_table(["Compiler", "Runs", "Fortran (s)", "Whole model (s)"], rows)


def report(target: Path) -> None:
    """Print runtimes and differences in Markdown."""
    print(f"Processor: {platform.processor()}\n")
    for name in NAMES:
        compilers = sorted(path for path in (target / name).iterdir() if path.is_dir())
        reference = model_run.RESULTS / f"{name}.nc"
        names = list(model_run.read_variables(reference))
        print(f"## {name}\n\n### Runtimes: median (range)\n")
        report_runtimes(compilers)

        print("### Largest / mean difference to the reference results\n")
        rows = []
        for compiler in compilers:
            row = [compiler.name]
            found = differences(next(compiler.glob("*.nc")), reference, names)
            for variable, (largest, mean) in found.items():
                allowed = TOLERANCES[name][variable]
                too_large = largest > allowed["max"] or mean > allowed["mean"]
                row.append(f"{largest:.2g} / {mean:.2g}{' **too large**' * too_large}")
            rows.append(row)
        print_table(["Compiler", *names], rows)

        print("### Largest / mean difference between two compilers\n")
        rows = []
        for number, first in enumerate(compilers):
            for second in compilers[number + 1 :]:
                found = differences(
                    next(first.glob("*.nc")), next(second.glob("*.nc")), names
                )
                values = [
                    f"{largest:.2g} / {mean:.2g}" for largest, mean in found.values()
                ]
                rows.append([f"{first.name}, {second.name}", *values])
        print_table(["Compilers", *names], rows)

        for compiler in compilers:
            first, *others = sorted(compiler.glob("*.nc"))
            same = all(
                value == (0, 0)
                for other in others
                for value in differences(first, other, names).values()
            )
            answer = "identical" if same else "NOT identical"
            print(f"* {compiler.name}: repeated runs are {answer}")
        print()


if __name__ == "__main__":
    started = time.perf_counter()
    if sys.argv[1] == "run":
        run(sys.argv[2], sys.argv[3], Path(sys.argv[4]))
    else:
        report(Path(sys.argv[2]))
    print(f"{time.perf_counter() - started:.0f} s", file=sys.stderr)
