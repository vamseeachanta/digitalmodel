#!/usr/bin/env python
"""Write the SYNTHETIC riser-joint C-scan grids and registers used by the tests.

Every value written here comes from a seeded random generator and simple
physics. Nothing is read from, fitted to or copied from any field measurement.

The data stand in for an ultrasonic wall-thickness inspection of steel
drilling-riser main tubes, 21.25 in [540 mm] outside diameter by 0.875 in
[22.225 mm] nominal wall, grade X80, with three auxiliary lines:

- four C-scan grids (rows = axial stations, 64 circumferential stations,
  absolute wall in mm, blank cell = unmeasured station): a severe scan with a
  corroded patch and pits, a full-resolution window of a pit field, a moderate
  scan and a mild scan holding only two pits;
- a general-metal-loss results register, one row per scan, where life is
  (measured average wall - minimum required wall) / corrosion rate;
- a three-row weld flaw register.

Run from the repository root; the output is byte-for-byte reproducible:

    python scripts/ffs/generate_synthetic_riser_scans.py

``--check`` regenerates into memory and fails if the committed files differ.
"""

from __future__ import annotations

import argparse
import io
import sys
from pathlib import Path

import numpy as np
import pandas as pd

REPO = Path(__file__).resolve().parents[2]
OUT = REPO / "tests" / "asset_integrity" / "test_data" / "synthetic_riser_inspection"

SEED = 20261225
NOMINAL_MM = 22.225  # 0.875 in main-tube wall
N_CIRC = 64
PIT_THRESHOLD_MM = 0.90 * NOMINAL_MM  # pitting.DEFAULT_PIT_THRESHOLD_FRACTION

# Auxiliary-line nominal walls and required minimum walls (mm), all invented.
COMPONENTS = {
    # component: (nominal wall, required minimum wall, rate range mm/yr)
    "Line A": (NOMINAL_MM, 19.0, (0.07, 0.24)),
    "Line B": (25.4, 18.0, (0.08, 0.35)),
    "Line C": (25.4, 18.0, (0.10, 0.45)),
    "Line D": (12.7, 6.5, (0.10, 0.40)),
}
N_JOINTS = 26
GRID_JOINTS = ("J01", "J02", "J03")


def _background(rng: np.random.Generator, rows: int, mean: float) -> np.ndarray:
    """Sound wall: mill variation along the joint plus probe scatter."""
    axial = np.linspace(0.0, 2.0 * np.pi, rows)[:, None]
    circ = np.linspace(0.0, 2.0 * np.pi, N_CIRC, endpoint=False)[None, :]
    smooth = 0.12 * np.sin(axial * 1.5 + 0.4) + 0.10 * np.cos(circ * 2.0)  # ovality
    noise = rng.normal(0.0, 0.18, size=(rows, N_CIRC))
    # Keep sound wall above the pit threshold so no pit appears by chance.
    return np.clip(mean + smooth + noise, PIT_THRESHOLD_MM + 0.6, NOMINAL_MM + 1.6)


def _dimple(grid: np.ndarray, row: float, col: float, depth_mm: float,
            radius_rows: float, radius_cols: float) -> None:
    """Cut a smooth (Gaussian) pit; the circumferential direction wraps."""
    rows, cols = grid.shape
    r = np.arange(rows)[:, None] - row
    c = np.arange(cols)[None, :] - col
    c = (c + cols / 2) % cols - cols / 2
    shape = np.exp(-0.5 * ((r / radius_rows) ** 2 + (c / radius_cols) ** 2))
    grid -= depth_mm * shape


def _blank(rng: np.random.Generator, grid: np.ndarray, lead_rows: int,
           n_patches: int) -> None:
    """Unmeasured stations: a lead-in before probe contact and lift-off patches."""
    grid[:lead_rows, :] = np.nan
    rows, cols = grid.shape
    for _ in range(n_patches):
        r0 = int(rng.integers(lead_rows, rows - 3))
        c0 = int(rng.integers(0, cols - 2))
        grid[r0:r0 + int(rng.integers(1, 4)), c0:c0 + int(rng.integers(1, 3))] = np.nan


def _pit_field(rng: np.random.Generator, grid: np.ndarray, depths_mm: list[float],
               rows_span: tuple[int, int], spacing: int = 9) -> None:
    """Place well-separated pits (no two closer than ``spacing`` cells)."""
    placed: list[tuple[int, int]] = []
    for depth in depths_mm:
        while True:
            r = int(rng.integers(*rows_span))
            c = int(rng.integers(0, N_CIRC))
            if all(abs(r - pr) >= spacing or min(abs(c - pc), N_CIRC - abs(c - pc)) >= spacing
                   for pr, pc in placed):
                break
        placed.append((r, c))
        _dimple(grid, r, c, depth, float(rng.uniform(0.8, 1.4)), float(rng.uniform(0.7, 1.1)))


def scan_a_window(rng: np.random.Generator) -> np.ndarray:
    """Full-resolution window (4 mm pitch) of a pit field on sound wall."""
    g = _background(rng, 500, 21.95)
    _pit_field(rng, g, [6.6, 5.4, 4.8, 4.1, 3.6, 3.2, 2.9, 2.6, 2.4], (40, 460))
    _blank(rng, g, 0, 260)
    return g


def scan_a_ds8(rng: np.random.Generator) -> np.ndarray:
    """Severe scan, 32 mm pitch: a corroded patch at one end plus pits."""
    g = _background(rng, 375, 21.85)
    _dimple(g, 300, 20, 3.4, 18.0, 6.0)  # broad local thin area
    _pit_field(rng, g, [6.2, 4.5, 3.8, 3.0], (60, 260))
    _blank(rng, g, 30, 350)
    return g


def scan_b_ds8(rng: np.random.Generator) -> np.ndarray:
    """Moderate scan, 32 mm pitch: a shallow patch and a few pits."""
    g = _background(rng, 407, 22.05)
    _dimple(g, 120, 44, 2.2, 14.0, 5.0)
    _pit_field(rng, g, [5.6, 3.4, 2.8], (180, 400))
    _blank(rng, g, 55, 300)
    return g


def scan_c_ds8(rng: np.random.Generator) -> np.ndarray:
    """Mild scan, 32 mm pitch: sound wall with exactly two pits."""
    g = _background(rng, 375, 22.05)
    _pit_field(rng, g, [4.6, 3.1], (40, 360), spacing=40)
    _blank(rng, g, 15, 120)
    return g


def gml_register(rng: np.random.Generator) -> pd.DataFrame:
    """One row per scan; life = (avg wall - required wall) / rate."""
    rows = []
    for component, (nominal, required, (lo, hi)) in COMPONENTS.items():
        for j in range(1, N_JOINTS + 1):
            joint = f"J{j:02d}"
            ends = ("End 1", "End 2") if component == "Line A" else (component,)
            for end in ends:
                rate = float(rng.uniform(lo, hi))
                avg = nominal - float(rng.uniform(0.25, 0.10 * nominal))
                length = float(rng.uniform(75.0, 115.0) if component == "Line A"
                               else rng.uniform(45.0, 90.0) * nominal / 25.4)
                rows.append([component, joint, end, rate, avg, required, length])
    reg = pd.DataFrame(rows, columns=[
        "component", "joint_id", "scan_location", "corrosion_rate_mm_per_year",
        "measured_avg_wt_mm", "min_required_wt_mm", "averaging_length_mm",
    ])
    # The three gridded main-tube joints: severe, moderate and mild by design.
    fixed = {
        ("J01", "End 1"): (0.22, 19.95), ("J01", "End 2"): (0.18, 20.60),
        ("J02", "End 1"): (0.15, 20.90), ("J02", "End 2"): (0.12, 21.10),
        ("J03", "End 1"): (0.09, 21.60), ("J03", "End 2"): (0.08, 21.90),
    }
    for (joint, end), (rate, avg) in fixed.items():
        m = (reg.component == "Line A") & (reg.joint_id == joint) & (reg.scan_location == end)
        reg.loc[m, ["corrosion_rate_mm_per_year", "measured_avg_wt_mm"]] = [rate, avg]
    # Keep every other main-tube joint between the gridded extremes.
    others = (reg.component == "Line A") & ~reg.joint_id.isin(GRID_JOINTS)
    reg.loc[others, "measured_avg_wt_mm"] = reg.loc[others, "measured_avg_wt_mm"].clip(lower=20.1)
    reg = reg.round({"corrosion_rate_mm_per_year": 3, "measured_avg_wt_mm": 2,
                     "min_required_wt_mm": 2, "averaging_length_mm": 1})
    reg["min_life_years"] = (
        (reg.measured_avg_wt_mm - reg.min_required_wt_mm) / reg.corrosion_rate_mm_per_year
    ).round(2)
    reg["notes"] = "synthetic"
    reg = reg.sample(frac=1.0, random_state=SEED % 2**32).reset_index(drop=True)
    # Lead with a joint that has no grid, so tests can edit row 0 safely.
    lead = reg.index[~reg.joint_id.isin(GRID_JOINTS) & (reg.component == "Line A")][0]
    reg = pd.concat([reg.loc[[lead]], reg.drop(index=lead)], ignore_index=True)
    return reg[["component", "joint_id", "scan_location", "min_life_years",
                "corrosion_rate_mm_per_year", "measured_avg_wt_mm",
                "min_required_wt_mm", "averaging_length_mm", "notes"]]


FLAWS = pd.DataFrame(
    [["J05", "A", 18, 1.6, "ext", "B"],
     ["J11", "B", 12, 1.1, "emb", "A, C"],
     ["J19", "C", 9, 0.7, "int", "D"]],
    columns=["joint_id", "weld", "flaw_length_mm", "flaw_depth_mm", "flaw_type", "zones"],
)


def _grid_csv(grid: np.ndarray) -> str:
    out = io.StringIO()
    for row in np.round(grid, 3):
        out.write(",".join("" if np.isnan(v) else f"{v:.3f}".rstrip("0").rstrip(".")
                           for v in row) + "\n")
    return out.getvalue()


def build() -> dict[str, str]:
    rng = np.random.default_rng(SEED)
    files = {
        "ut_grid_scan-a_ds8.csv": _grid_csv(scan_a_ds8(rng)),
        "ut_grid_scan-a_window_fullres.csv": _grid_csv(scan_a_window(rng)),
        "ut_grid_scan-b_ds8.csv": _grid_csv(scan_b_ds8(rng)),
        "ut_grid_scan-c_ds8.csv": _grid_csv(scan_c_ds8(rng)),
        "gml_results_register.csv": gml_register(rng).to_csv(index=False, lineterminator="\n"),
        "flaw_register.csv": FLAWS.to_csv(index=False, lineterminator="\n"),
    }
    return files


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--check", action="store_true",
                        help="fail if the committed files differ from a fresh build")
    args = parser.parse_args(argv)
    files = build()
    if args.check:
        stale = [n for n, text in files.items()
                 if not (OUT / n).exists() or (OUT / n).read_bytes() != text.encode("utf-8")]
        if stale:
            print("stale synthetic fixtures: " + ", ".join(stale))
            return 1
        return 0
    OUT.mkdir(parents=True, exist_ok=True)
    for name, text in files.items():
        (OUT / name).write_text(text, encoding="utf-8", newline="\n")
        print(f"wrote {(OUT / name).relative_to(REPO)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
