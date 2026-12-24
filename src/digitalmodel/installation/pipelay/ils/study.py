"""Parametric study of S-lay with a rigid in-line structure.

The design varies ten independent quantities by Latin hypercube. Stinger
radius, lay tension, submerged weight, structure weight and end stiffness
follow from ratios, so every sample is a lay configuration that can exist and
the validity range is a plain box in the sampled quantities.
"""

from __future__ import annotations

import csv
import hashlib
import json
import math
import os
import platform
from collections.abc import Iterable, Mapping
from concurrent.futures import ProcessPoolExecutor
from dataclasses import dataclass
from pathlib import Path

import numpy as np
import scipy
from scipy.stats import qmc

from digitalmodel.installation.pipelay.ils.beam import BeamConvergenceError
from digitalmodel.installation.pipelay.ils.closed_form import (
    overbend_end_curvature,
    sagbend_end_curvature,
)
from digitalmodel.installation.pipelay.ils.model import (
    InLineStructure,
    SlayCase,
    SlayModel,
)
from digitalmodel.installation.pipelay.ils.section import PipeSection
from digitalmodel.common.limits import within_limit

STEEL_WEIGHT_N_PER_M3 = 7850.0 * 9.80665
MAX_LIFT_OFF_DEG = 75.0
# Supported stinger length over sqrt(EI/T). Below this the pipe never settles on
# the arc and the overbend end equations lose their meaning.
MIN_WRAP_RATIO = 2.5
SOLVER_FILES = ("section.py", "beam.py", "closed_form.py", "model.py", "study.py")


@dataclass(frozen=True)
class Parameter:
    name: str
    lower: float
    upper: float
    log: bool
    unit: str
    meaning: str


PARAMETERS: tuple[Parameter, ...] = (
    Parameter("outer_diameter_m", 0.2191, 0.9144, False, "m", "Steel outer diameter D"),
    Parameter("diameter_to_thickness", 15.0, 40.0, False, "-", "D/t"),
    Parameter("smys_pa", 360e6, 485e6, False, "Pa", "Specified minimum yield strength"),
    Parameter("weight_ratio", 0.15, 1.5, True, "-",
              "Submerged pipe weight over steel weight in air"),
    Parameter("top_height_m", 40.0, 1000.0, True, "m",
              "Firing line above seabed: water depth plus height above sea"),
    Parameter("stinger_strain", 0.0005, 0.0025, True, "-", "D/(2R), stinger radius R"),
    Parameter("sagbend_strain", 0.0002, 0.0015, True, "-",
              "D*w/(2H), horizontal tension H"),
    Parameter("length_to_diameter", 4.0, 25.0, False, "-", "Rigid structure length over D"),
    Parameter("structure_weight_ratio", 0.01, 0.30, True, "-",
              "Submerged structure weight over H"),
    Parameter("end_flexibility_ratio", 0.05, 5.0, True, "-",
              "EI/(k*D), end rotational stiffness k"),
)
NAMES = tuple(p.name for p in PARAMETERS)


def case_from_sample(sample: Mapping[str, float]) -> SlayCase:
    """Lay configuration of one design point."""
    d = sample["outer_diameter_m"]
    pipe = PipeSection(d, d / sample["diameter_to_thickness"], sample["smys_pa"])
    weight = sample["weight_ratio"] * pipe.steel_area_m2 * STEEL_WEIGHT_N_PER_M3
    horizontal = d * weight / (2 * sample["sagbend_strain"])
    top = sample["top_height_m"]
    ils = InLineStructure(
        sample["length_to_diameter"] * d, sample["structure_weight_ratio"] * horizontal,
        pipe.bending_stiffness_nm2 / (sample["end_flexibility_ratio"] * d))
    return SlayCase(pipe, weight, top, 0.0, d / (2 * sample["stinger_strain"]),
                    horizontal + weight * top, ils)


def sample_from_case(case: SlayCase) -> dict[str, float]:
    """Inverse of :func:`case_from_sample`; the surrogate uses it for any case."""
    if case.structure is None:
        raise ValueError("the case has no in-line structure")
    pipe, ils, line = case.section, case.structure, case.line()
    d, w = pipe.outer_diameter_m, case.submerged_weight_n_per_m
    return {
        "outer_diameter_m": d,
        "diameter_to_thickness": d / pipe.wall_thickness_m,
        "smys_pa": pipe.smys_pa,
        "weight_ratio": w / (pipe.steel_area_m2 * STEEL_WEIGHT_N_PER_M3),
        "top_height_m": case.top_height_m,
        "stinger_strain": d / (2 * case.stinger_radius_m),
        "sagbend_strain": d / (2 * line.catenary_parameter_m),
        "length_to_diameter": ils.length_m / d,
        "structure_weight_ratio": ils.submerged_weight_n / line.horizontal_tension_n,
        "end_flexibility_ratio": pipe.bending_stiffness_nm2
        / (ils.end_rotational_stiffness_nm_per_rad * d),
    }


def closed_form_strains(case: SlayCase) -> tuple[float, float]:
    """Elastic hogging and sagging strain at the structure ends."""
    pipe, ils, line = case.section, case.structure, case.line()
    ei = pipe.bending_stiffness_nm2
    c = ei / ils.end_rotational_stiffness_nm_per_rad
    hog = overbend_end_curvature(
        tension_n=case.tension_n, normal_weight_n_per_m=case.submerged_weight_n_per_m,
        bending_stiffness_nm2=ei, stinger_radius_m=case.stinger_radius_m,
        structure_length_m=ils.length_m, end_flexibility_m=c)
    sag = sagbend_end_curvature(
        horizontal_tension_n=line.horizontal_tension_n,
        submerged_weight_n_per_m=case.submerged_weight_n_per_m, bending_stiffness_nm2=ei,
        structure_weight_n=ils.submerged_weight_n, end_flexibility_m=c)
    return float(pipe.bending_strain(hog)), float(pipe.bending_strain(sag))


def cut_reasons(case: SlayCase) -> list[str]:
    """Limits of the study that are not a range of one sampled quantity."""
    line, reasons = case.line(), []
    angle = math.degrees(line.lift_off_angle_rad)
    if not within_limit(angle, MAX_LIFT_OFF_DEG):
        reasons.append(f"lift-off angle {angle:.1f} deg is above {MAX_LIFT_OFF_DEG:g}")
    wrap = (line.lift_off_angle_rad * case.stinger_radius_m
            / math.sqrt(case.section.bending_stiffness_nm2 / case.tension_n))
    if not within_limit(MIN_WRAP_RATIO, wrap):
        reasons.append(f"pipe is supported on the stinger over {wrap:.2f} bending lengths, "
                       f"below {MIN_WRAP_RATIO:g}")
    return reasons


def design(count: int, seed: int) -> list[dict[str, float]]:
    """``count`` Latin hypercube points that pass :func:`cut_reasons`."""
    if count < 1:
        raise ValueError("count must be at least 1")
    rows: list[dict[str, float]] = []
    sampler = qmc.LatinHypercube(len(PARAMETERS), seed=seed)
    while len(rows) < count:
        for unit in sampler.random(count):
            row = {}
            for p, u in zip(PARAMETERS, unit):
                row[p.name] = (p.lower * (p.upper / p.lower) ** u if p.log
                               else p.lower + (p.upper - p.lower) * u)
            if not cut_reasons(case_from_sample(row)):
                rows.append(row)
    return rows[:count]


OUTPUTS = ("status", "stinger_radius_m", "tension_n", "submerged_weight_n_per_m",
           "structure_weight_n", "end_stiffness_nm_per_rad", "pipe_lift_off_deg",
           "max_lift_off_deg", "pipe_hog_strain", "pipe_sag_strain", "ils_hog_strain",
           "ils_sag_strain", "hog_position_m", "sag_position_m", "sag_centre_height_m",
           "closed_form_hog_strain", "closed_form_sag_strain")


def run_sample(sample: Mapping[str, float]) -> dict[str, float | str]:
    """Solve one design point; a failed solution is recorded, never dropped."""
    case = case_from_sample(sample)
    hog, sag = closed_form_strains(case)
    out: dict[str, float | str] = dict(sample)
    out.update(
        stinger_radius_m=case.stinger_radius_m, tension_n=case.tension_n,
        submerged_weight_n_per_m=case.submerged_weight_n_per_m,
        structure_weight_n=case.structure.submerged_weight_n,
        end_stiffness_nm_per_rad=case.structure.end_rotational_stiffness_nm_per_rad,
        closed_form_hog_strain=hog, closed_form_sag_strain=sag)
    try:
        r = SlayModel(case).sweep()
    except BeamConvergenceError as exc:
        return {**out, "status": f"not converged: {exc}"}
    out.update(
        status="ok", pipe_lift_off_deg=r.pipe_lift_off_angle_deg,
        max_lift_off_deg=r.max_lift_off_angle_deg, pipe_hog_strain=r.pipe_hog_strain,
        pipe_sag_strain=r.pipe_sag_strain, ils_hog_strain=r.ils_hog_strain,
        ils_sag_strain=r.ils_sag_strain, hog_position_m=r.hog_position_m,
        sag_position_m=r.sag_position_m, sag_centre_height_m=r.sag_centre_height_m)
    return out


def run_samples(samples: Iterable[Mapping[str, float]], workers: int = 1) -> list[dict]:
    """Solve design points in order, on ``workers`` processes."""
    samples = list(samples)
    if workers <= 1:
        return [run_sample(s) for s in samples]
    for name in ("OMP_NUM_THREADS", "OPENBLAS_NUM_THREADS", "MKL_NUM_THREADS"):
        os.environ.setdefault(name, "1")
    with ProcessPoolExecutor(workers) as pool:
        return list(pool.map(run_sample, samples, chunksize=8))


def write_rows(path: Path, rows: list[dict]) -> str:
    """Write the raw table and return its SHA-256."""
    path.parent.mkdir(parents=True, exist_ok=True)
    with path.open("w", encoding="utf-8", newline="") as handle:
        writer = csv.DictWriter(handle, ("case", *NAMES, *OUTPUTS), lineterminator="\n")
        writer.writeheader()
        for i, row in enumerate(rows):
            writer.writerow({"case": i, **{
                k: f"{v:.9g}" if isinstance(v, float) else v for k, v in row.items()}})
    return hashlib.sha256(path.read_bytes()).hexdigest()


def read_rows(path: Path) -> list[dict]:
    """Read a raw table back; text stays text only in ``status``."""
    with path.open(encoding="utf-8", newline="") as handle:
        return [{k: (v if k == "status" else float(v) if v else math.nan)
                 for k, v in row.items()} for row in csv.DictReader(handle)]


def as_matrix(rows: list[Mapping[str, float]]) -> np.ndarray:
    return np.array([[row[n] for n in NAMES] for row in rows], dtype=float)


def source_sha256() -> str:
    """Digest of the files that determine the raw results (line endings normalised)."""
    digest = hashlib.sha256()
    for name in SOLVER_FILES:
        data = (Path(__file__).parent / name).read_bytes().replace(b"\r\n", b"\n")
        digest.update(name.encode() + b"\0" + data + b"\0")
    return digest.hexdigest()


def generate(directory: Path, sets: Mapping[str, Mapping[str, int]], workers: int = 1) -> dict:
    """Solve named design sets and write raw tables plus ``manifest.json``.

    ``sets`` maps a name to ``{"count": n, "seed": k}``. Raw tables are working
    data, not for version control; the manifest identifies them.
    """
    manifest: dict = {
        "schema": "ils-slay-study-1",
        "parameters": [vars(p) for p in PARAMETERS],
        "maximum_lift_off_deg": MAX_LIFT_OFF_DEG,
        "minimum_wrap_ratio": MIN_WRAP_RATIO,
        "solver_sources": list(SOLVER_FILES),
        "solver_sha256": source_sha256(),
        "versions": {"python": platform.python_version(), "numpy": np.__version__,
                     "scipy": scipy.__version__},
        "sets": {},
    }
    for name, spec in sets.items():
        rows = run_samples(design(spec["count"], spec["seed"]), workers)
        digest = write_rows(directory / f"{name}.csv", rows)
        manifest["sets"][name] = {
            "count": spec["count"], "seed": spec["seed"], "file": f"{name}.csv",
            "sha256": digest, "converged": sum(r["status"] == "ok" for r in rows)}
    (directory / "manifest.json").write_text(
        json.dumps(manifest, indent=2) + "\n", encoding="utf-8", newline="\n")
    return manifest
