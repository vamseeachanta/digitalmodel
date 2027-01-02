"""Compare DTCHull whole-model drag with the DTC tank test, without a solver.

Use --archive for the earlier modified case, or --case for the v2606 tutorial.
The two inputs must stay distinguishable even when the mesh counts agree.
"""

import argparse
import gzip
import hashlib
import os
import sys
import tempfile
from pathlib import Path

import numpy as np

ROOT = Path(__file__).resolve().parents[2]
if __name__ == "__main__":
    sys.path.insert(0, str(ROOT / "src"))

ARCHIVE = ROOT / "docs/domains/cfd/benchmarks/dtchull"
# el Moctar, Shigunov & Zorn, Table 4, 1.668 m/s, whole model.
# https://www.uni-due.de/imperia/md/content/inam/paper_post_panamax_container_ship.pdf#page=4
TANK_N = 31.83
COLUMNS = "Time total_x total_y total_z pressure_x pressure_y pressure_z viscous_x viscous_y viscous_z"
STL_SHA256 = "7fbb7c4441506587cab1fc7464ae6765dfc1df56322668fb208db54e56675f7a"


def check_tutorial(case, surface):
    """Pin dictionaries and geometry independently of where the STL is staged."""
    for row in (ARCHIVE / "template-md5.txt").read_text().splitlines():
        checksum, name = row.split()
        data = (case / name).read_bytes()
        if hashlib.md5(data, usedforsecurity=False).hexdigest() != checksum:
            raise ValueError(f"v2606 tutorial mismatch in {name}")
    if hashlib.sha256(surface.read_bytes()).hexdigest() != STL_SHA256:
        raise ValueError("DTC surface mismatch")


def native_history(case):
    """Guard the reference condition before reading native force output."""
    check_tutorial(case, case / "constant/triSurface/DTC-scaled.stl.gz")
    return case / "postProcessing/forces/0/force.dat"


def read_history(path):
    """Require all 4,000 LTS samples. Reject swapped fields and broken restarts."""
    from digitalmodel.solvers.openfoam.force_cycle_average import analyse

    return read_forces(path, 4000), analyse(path)


def read_forces(path, steps):
    """Validate a complete v2606 history and return whole-model x drag (N)."""
    with path.open() as stream:
        headers = [line[1:].split() for line in stream if line.startswith("#")]
    if [h for h in headers if h[:1] == ["Time"]] != [COLUMNS.split()]:
        raise ValueError("unexpected force columns")
    data = np.loadtxt(path, ndmin=2)
    if data.shape != (steps, 10) or not np.array_equal(
        data[:, 0], np.arange(1, steps + 1)
    ):
        raise ValueError(f"expected iterations 1 through {steps} in order")
    if not np.isfinite(data).all():
        raise ValueError("non-finite force")
    # Mid-plane symmetry and negative x flow. The CSV has six significant figures.
    forces = -2 * data[:, [1, 4, 7]]
    if not np.allclose(forces[:, 0], forces[:, 1] + forces[:, 2], rtol=2e-5, atol=2e-4):
        raise ValueError("pressure and viscous drag do not sum to total drag")
    return forces


def archived_history():
    """Feed the retained CSV to the same native reader and cycle estimator."""
    if not os.environ.get("TMPDIR"):
        raise SystemExit("set TMPDIR to a writable folder for the archive readback")
    with (
        gzip.open(ARCHIVE / "forces.csv.gz", "rt") as src,
        tempfile.NamedTemporaryFile(
            mode="w", encoding="utf-8", dir=os.environ["TMPDIR"], suffix=".dat"
        ) as out,
    ):
        out.write("# " + src.read().replace(",", " "))
        out.flush()
        return read_history(Path(out.name))


def window_stats(forces, width):
    """Two adjacent, non-overlapping windows, drift relative to the older mean."""
    if (
        isinstance(width, bool)
        or not isinstance(width, (int, np.integer))
        or width <= 0
        or 2 * width > len(forces)
    ):
        raise ValueError("need two complete windows of a whole number of rows")
    previous = forces[-2 * width : -width, 0].mean()
    latest = forces[-width:]
    total, pressure, viscous = latest.mean(axis=0)
    if min(previous, total) <= 0:
        raise ValueError("expected positive mean resistance")
    return dict(
        previous_N=previous,
        total_N=total,
        pressure_N=pressure,
        viscous_N=viscous,
        drift_pct=100 * abs(total - previous) / previous,
        scatter_pct=100 * latest[:, 0].std() / total,
    )


def compare(forces, width):
    """Add the DTC tank comparison only for DTC reference runs."""
    stats = window_stats(forces, width)
    # A missed or repeated half-model doubling gives 0.5 or 2 times the tank
    # force. The band edges sit midway on a log scale, at 1/sqrt(2) and sqrt(2).
    if not TANK_N / 2**0.5 < stats["total_N"] < TANK_N * 2**0.5:
        raise ValueError(
            f"total {stats['total_N']:.6g} N is outside 0.707 to 1.414 times the "
            f"{TANK_N} N tank force: check the force units (N) and that the "
            "half-model force is doubled once"
        )
    return dict(**stats, error_pct=100 * (stats["total_N"] / TANK_N - 1))


def plot(forces, label, path):
    """Show the fixed-window diagnostic, excluding the first 800 startup steps."""
    import matplotlib.pyplot as plt

    fig, (ax, drift) = plt.subplots(
        2, 1, figsize=(9, 5), sharex=True, layout="constrained"
    )
    ends = np.arange(1200, 4001, 400)
    means = forces[800:, 0].reshape(-1, 400).mean(axis=1)
    ax.set_title(f"{label}   /   400-iteration means", loc="left", weight="bold")
    ax.axhline(TANK_N, color="#a44620", linestyle="--", label=f"Tank  {TANK_N} N")
    ax.plot(ends, means, "o-", color="#145570", label="Full model")
    ax.legend(frameon=False, ncols=2, loc="lower right")
    ax.set_ylabel("Resistance (N)")
    changes = 100 * np.abs(np.diff(means)) / means[:-1]
    drift.bar(ends[1:], changes, width=220, color="#337878")
    drift.axhline(0.2, linestyle="--", color="#a44620", label="Drift limit  0.2%")
    drift.legend(frameon=False)
    drift.set_ylabel("Absolute drift (%)")
    drift.set_xlabel("Last iteration of window")
    drift.set_xticks(ends)
    for panel in (ax, drift):
        panel.spines[["top", "right"]].set_visible(False)
        panel.grid(axis="y", alpha=0.2)
    with path.open("xb") as out:
        fig.savefig(out, format="png", dpi=150)
    plt.close(fig)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    source = parser.add_mutually_exclusive_group(required=True)
    source.add_argument("--archive", action="store_true")
    source.add_argument("--case", type=Path)
    parser.add_argument("--figure", type=Path, help="new PNG file")
    args = parser.parse_args()
    if args.archive:
        forces, cycles = archived_history()
        label = "Archived DTC, 16 ranks"
    else:
        forces, cycles = read_history(native_history(args.case))
        label = "DTC tutorial case"
    print(label, "• tank", TANK_N, "N • force diagnostic only")
    print("Cycle estimator:", cycles["settling_verdict"])
    period = cycles["envelope_period"]
    for name, width in [("Fixed", 400), ("Pressure period", period)]:
        if not width or 2 * width > len(forces):
            print(name, "drift unavailable")
            continue
        stats = compare(forces, int(width))
        print(name, int(width), *(f"{k}={v:.6f}" for k, v in stats.items()))
    if "central_value" in cycles:
        central = cycles["central_value"]["total"]
        se = central["standard_error"]
        print(
            "Central mean (N)",
            -2 * central["mean"],
            "SE (N)",
            None if se is None else 2 * se,
        )
    if args.figure:
        plot(forces, label, args.figure)


if __name__ == "__main__":
    main()
