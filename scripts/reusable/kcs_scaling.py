"""Run three public KCS coarse cases serially via the repository rerun harness.

PYTHONPATH=src python scripts/reusable/kcs_scaling.py run
"""

import argparse
import csv
import hashlib
import json
import os
import re
import subprocess
import tempfile
import time
from dataclasses import replace
from pathlib import Path

from digitalmodel.solvers.openfoam.force_cycle_average import analyse
from digitalmodel.solvers.openfoam.validation import kcs_scaling as study


def run() -> Path:
    if os.nice(0) < 10:
        os.nice(10 - os.nice(0))
    root = Path(tempfile.mkdtemp(prefix="kcs-", dir=os.environ["TMPDIR"])).resolve()
    print(root, flush=True)
    deadline = time.monotonic() + 11 * 3600
    for config in cases():
        execute(root, config, deadline)
    return root


def cases():
    small = study.configuration(1)
    return small, study.configuration(2), replace(small, name="kcs_block")


def execute(root, config, deadline):
    case = study.generate(
        root / "templates", config, structured=config.name == "kcs_block"
    )
    env = dict(os.environ, PYTHONPATH=str(study.ROOT / "src"), OPENBLAS_NUM_THREADS="1")
    subprocess.run(
        [
            "timeout",
            "-k",
            "30",
            str(max(1, int(deadline - time.monotonic()))),
            study.ROOT / "scripts/cfd/rerun_case.sh",
            "--case",
            case,
            "--name",
            config.name,
            "--np",
            "1",
            "--functions",
            case / "functions.txt",
            "--pin",
            "v2606",
            "--out",
            root / "runs",
            "--work",
            root / "scratch",
        ],
        check=True,
        env=env,
    )


def read_run(root: Path, config) -> tuple[dict, dict]:
    """Allowlist public measures. Host details and file paths stay in scratch."""
    directory = root / "runs" / config.name
    manifest = json.loads((directory / "manifest.json").read_text())
    summary = json.loads((directory / "summary.json").read_text())
    if (
        manifest["allrun_rc"]
        or manifest["openfoam"]["version"] != "v2606"
        or manifest["decomposition"]["ranks"] != 1
    ):
        raise ValueError("Run failed or changed version/rank count")
    archive = directory / "results.tar.zst"

    def member(name):
        return subprocess.check_output(["tar", "--zstd", "-xOf", archive, name])

    template = root / "templates" / config.name
    if any(
        member(f"system/{name}") != (template / "system" / name).read_bytes()
        for name in ("fvSchemes", "fvSolution", "blockMeshDict")
    ):
        raise ValueError("Run does not match its template")
    mesh = member("log.checkMesh").decode()
    surface = member(f"postProcessing/snapshots/{study.STEPS}/hull.vtp")
    residuals = member("postProcessing/residuals/0/solverInfo.dat")
    force = member("postProcessing/forces/0/force.dat")
    y = summary["yPlus"]["hull"]
    if y["time"] != study.STEPS:
        raise ValueError("Missing final y+")
    peaks = study.residual_peaks(residuals.decode())
    with tempfile.TemporaryDirectory(dir=os.environ["TMPDIR"]) as tmp:
        path = Path(tmp) / "force.dat"
        path.write_bytes(force)
        values = study.force_screen(path, config)
        cycles = analyse(path)
        rows = study.ship.read_force_rows(path, window=2 * study.WINDOW)

    def mesh_value(pattern, cast=float):
        return cast(re.search(pattern, mesh)[1])

    block = config.name == "kcs_block"
    cells = mesh_value(r"cells:\s+(\d+)", int)
    hexes = mesh_value(r"hexahedra:\s+(\d+)", int)
    if cells != manifest["mesh_cells"] or (block and cells != hexes):
        raise ValueError("Mesh identity mismatch")
    placement = study.ship.hull_placement(config)
    run = dict(
        case=config.name,
        mesher="blockMesh" if block else "snappyHexMesh",
        lpp_m=config.lpp,
        speed_m_s=config.velocity,
        froude=config.froude,
        reynolds=config.reynolds,
        reference_area_m2=config.wetted_surface,
        # Nominal spacing just below still water before boundary fitting.
        dx_over_lpp=(6.65 / 60 if block else 42 / 16 / 64)
        * config.hull_scale
        / config.lpp,
        dz_over_lpp=(0.06 if block else (0.244 - 0.185) / 2)
        * config.hull_scale
        / config.lpp,
        input_speed_m_s=float(study.ship.ship_resistance_tokens(config)["UMEAN"]),
        cells=cells,
        hexahedra=hexes,
        mesh_ok="Mesh OK." in mesh,
        max_non_ortho_deg=mesh_value(r"non-orthogonality Max: (\S+)"),
        mean_non_ortho_deg=mesh_value(r"non-orthogonality Max: \S+ average: (\S+)"),
        faces_over_70_deg=sum(
            map(int, re.findall(r"severely non-orthogonal .*?faces: (\d+)", mesh))
        ),
        max_skew=mesh_value(r"Max skewness = (\S+)"),
        y_plus_min=y["min"],
        y_plus_mean=y["average"],
        y_plus_max=y["max"],
        **study.snapshot_geometry(surface, placement["waterline_z"]),
        **values,
        **{k + "_peak": v for k, v in peaks.items()},
        settling=cycles["settling_verdict"],
        envelope=cycles["envelope_verdict"],
        period_steps=cycles["envelope_period"],
        solver_s=manifest["wall_s"]["interFoam"],
        allrun_s=manifest["wall_s"]["allrun"],
    )
    failed = study.failures(run)
    run.update(
        status="FAIL" if failed else "PASS",
        failures=", ".join(failed),
        time_to_gate_s=None if failed else run["solver_s"],
    )
    # Retain a small non-overlapping trace for the page, independent of raw logs.
    q = 0.5 * config.density * config.wetted_surface * config.velocity**2
    trace = [
        -2 * sum(r.total for r in rows[i : i + 40]) / 40 / q
        for i in range(0, len(rows), 40)
    ]
    evidence = dict(
        case=config.name,
        completed_utc=manifest["written_utc"],
        build=manifest["openfoam"]["build"],
        exit_code=manifest["allrun_rc"],
        sha256={
            key: hashlib.sha256(data).hexdigest()
            for key, data in {
                "force.dat": force,
                "solverInfo.dat": residuals,
                "hull.vtp": surface,
                "kcs.stl": (template / "constant/triSurface/kcs.stl").read_bytes(),
                "template-md5.txt": (directory / "template-md5.txt").read_bytes(),
            }.items()
        },
        ct_40_step_means_from_1201=trace,
    )
    return run, evidence


def reduce_cases(root: Path, out: Path) -> bool:
    """Read three runs under root and write their report to out.

    Both arguments must be pathlib.Path objects naming directories. The
    output directory may be new and must resolve to a different location
    from each input run. Reject symlinks and hard-linked files at report paths.
    """
    for name, path in (("root", root), ("out", out)):
        if not isinstance(path, Path):
            raise TypeError(f"{name} must be a pathlib.Path")
    configs = cases()
    if out.resolve() in {(root / "runs" / c.name).resolve() for c in configs}:
        raise ValueError("out must differ from every input run directory")
    # The CLI also writes the figure immediately after reduction.
    for name in ("manifest.json", "trend.json", "trend.csv", "comparison.png"):
        target = out / name
        if target.is_symlink() or (target.exists() and target.stat().st_nlink > 1):
            raise ValueError(f"Refusing linked output file: {name}")

    results = [read_run(root, c) for c in configs]
    rows, runs = zip(*results)
    if (
        len({r["build"] for r in runs}) != 1
        or runs[0]["sha256"]["kcs.stl"] != runs[2]["sha256"]["kcs.stl"]
    ):
        raise ValueError("Conflicting solver builds or hulls")
    if abs(rows[2]["cells"] / rows[0]["cells"] - 1) > 0.05:
        raise ValueError("Coarse cell counts differ by more than 5%")
    manifest = dict(
        study="Fixed even keel, bare KCS, half domain, interFoam localEuler, kOmegaSST",
        command="PYTHONPATH=src python scripts/reusable/kcs_scaling.py run",
        ranks=1,
        nice=10,
        steps=study.STEPS,
        window_steps=study.WINDOW,
        density_kg_m3=configs[0].density,
        nu_m2_s=configs[0].nu,
        gravity_m_s2=study.ship.GRAVITY,
        input_nu_m2_s=float(study.ship.ship_resistance_tokens(configs[0])["NU"]),
        reference=study.ship.REFERENT_ROW_ID,
        tank_ct=study.ship.load_referent().ct,
        method="ITTC 7.5-02-02-01 (2021), p. 10, ITTC-1957 correlation",
        mesh="snappyHexMesh scale 0.38 with six planar refinements, or fitted 80 x 21 x 32 blockMesh",
        criteria="Mesh OK, settled force_cycle_average, drift <= 0.2% of previous mean, final population SD <= 1% of mean, last 100 initial residuals <= 1e-4 (p_rgh, k, omega), Cv within 5% of ITTC. Row A also requires V1 (3%) and V2a (-15% to +6%).",
        scaling="FAIL" if any(r["failures"] for r in rows[:2]) else "PASS",
        grid_convergence_index=None,
        rudder_increment=None,
        bilge_keel_increment=None,
        untested="No three settled grids, no appendage increments. Raw tank time series not checked.",
        runs=runs,
    )
    out.mkdir(parents=True, exist_ok=True)
    for name, data in (("manifest", manifest), ("trend", rows)):
        (out / f"{name}.json").write_text(
            json.dumps(data, indent=2, allow_nan=False) + "\n"
        )
    with (out / "trend.csv").open("w", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)
    return all(row["status"] == "PASS" for row in rows)


def plot(out: Path) -> None:
    """Rebuild comparison.png in a pathlib.Path directory of published results.

    Each of the three cases supplies finite real Cv, Cf and 20 trace means.
    Refuse symbolic and hard links at the figure path.
    """
    import numpy as np
    from matplotlib.figure import Figure

    from digitalmodel.common.validate import finite_values

    if not isinstance(out, Path):
        raise TypeError("out must be a pathlib.Path")
    rows = json.loads((out / "trend.json").read_text())
    manifest = json.loads((out / "manifest.json").read_text())
    labels = ["Snappy · L", "Snappy · 2L", "Block · L"]
    x = np.arange(len(labels))
    steps = np.arange(1220.5, 2001, 40)
    trace = "ct_40_step_means_from_1201"
    means = finite_values(trace, [run.get(trace) for run in manifest["runs"]])
    cv = finite_values("cv", [row.get("cv") for row in rows])
    cf = finite_values("cf_ittc57", [row.get("cf_ittc57") for row in rows])
    if means.shape != (len(labels), len(steps)):
        raise ValueError(f"Expected one complete {trace} series per case")
    if cv.shape != x.shape or cf.shape != x.shape:
        raise ValueError("Expected one cv and cf_ittc57 pair per case")

    fig = Figure(figsize=(10, 3.6), layout="constrained")
    history, friction = fig.subplots(1, 2, width_ratios=(1.35, 1))
    colors = ["#016b77", "#ca5310", "#544490"]
    for values, color, label in zip(means, colors, labels, strict=True):
        history.plot(steps, 1000 * values, color=color, label=label, lw=2.3)
    history.axvline(1600, color="#7b8795", ls="--", lw=1)
    history.set(
        xlim=(1200, 2000),
        xlabel="Iteration  ·  40-step means",
        ylabel="Total coefficient × 1,000",
    )
    history.legend(
        frameon=True,
        framealpha=1,
        edgecolor="none",
        fontsize=9,
        loc="center",
        ncol=3,
        handlelength=1,
    )
    friction.bar(x, 1000 * cv, width=0.54, color=colors)
    friction.scatter(
        x,
        1000 * cf,
        marker="_",
        s=1250,
        color="#202631",
        linewidths=2.5,
        label="ITTC-1957",
        zorder=3,
    )
    friction.set(
        xticks=x,
        xticklabels=labels,
        ylabel="Viscous coefficient × 1,000",
        ylim=(0, 3.45),
    )
    friction.tick_params(axis="x", labelsize=9)
    friction.legend(frameon=False, handletextpad=1.3, loc="upper right")
    for ax, title in ((history, "Force history"), (friction, "Friction comparison")):
        ax.set_title(title, loc="left", weight="bold", pad=10)
        ax.spines[:].set_visible(False)
        ax.tick_params(length=0, pad=6)
        ax.grid(axis="y", color="#dbe2ea")
        ax.set_axisbelow(True)
    target = out / "comparison.png"
    if target.is_symlink() or (target.exists() and target.stat().st_nlink > 1):
        raise ValueError(f"Refusing linked output file: {target.name}")
    fig.savefig(target, dpi=160)


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("action", choices=["run", "reduce", "plot"])
    parser.add_argument("--root", type=Path, help="Root printed by run, for reduce")
    parser.add_argument(
        "--out", type=Path, default=study.ROOT / "docs/domains/openfoam/kcs-scaling"
    )
    args = parser.parse_args()
    if args.action == "reduce" and not args.root:
        parser.error("reduce requires --root")
    if args.action == "plot":
        plot(args.out)
    else:
        passed = reduce_cases(run() if args.action == "run" else args.root, args.out)
        plot(args.out)
        if not passed:
            raise SystemExit("Coarse screen failed. See trend.csv for failed checks.")
