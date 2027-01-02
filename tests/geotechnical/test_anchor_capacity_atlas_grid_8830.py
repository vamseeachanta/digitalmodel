"""Pin every value in the published anchor_capacity atlas grid (#8830).

The second reader could not open ``grid.parquet``. This test opens it and checks
each of its 125 rows against the suction-caisson formulas worked by hand here,
not by calling ``suction_anchor_capacity``:

    plug uplift    = alpha*Su*pi*D*L + Nc*Su*pi/4*D**2
    wall pull-out  = alpha*Su*pi*(D + Di)*L + Nc*Su*pi/4*(D**2 - Di**2), Di = D - 2t
    capacity       = min(plug uplift, wall pull-out)

alpha, Nc and t come from the recorded input template
``examples/workflows/anchor-capacity/input.yml``, whose SHA-256 the manifest
records. Worked by hand for the first row (D 2 m, L 10 m, Su 20 kPa):
plug = 0.65*20*pi*2*10 + 9*20*pi/4*4 = 260*pi + 180*pi = 440*pi = 1382.300768 kN;
wall (Di 1.92 m) = 0.65*20*pi*3.92*10 + 9*20*pi/4*(4 - 3.6864) = 509.6*pi + 14.112*pi
= 523.712*pi = 1645.290 kN > plug, so plug uplift governs.
"""

from __future__ import annotations

import hashlib
import json
import math
from itertools import product
from pathlib import Path

import pytest
import yaml
from digitalmodel.parametric import historical_provenance as history

ROOT = Path(__file__).resolve().parents[2]
ATLAS = ROOT / "atlases" / "anchor_capacity" / "1187373bc4ed"
TEMPLATE = ROOT / "examples" / "workflows" / "anchor-capacity" / "input.yml"
GRID_SHA256 = "a2585d65761504384f2af790fe6b4bed9fe8bdeca8eb1ec737014e5da490379e"


def _hand_capacity(d: float, length: float, su: float, alpha: float, nc: float, t: float) -> float:
    di = d - 2.0 * t
    plug = alpha * su * math.pi * d * length + nc * su * math.pi / 4.0 * d**2
    wall = alpha * su * math.pi * (d + di) * length + nc * su * math.pi / 4.0 * (d**2 - di**2)
    return min(plug, wall)


def _sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def test_grid_bytes_match_provenance_and_template_digest() -> None:
    assert _sha256(ATLAS / "grid.parquet") == GRID_SHA256
    provenance = history.load_index(ROOT)
    entry = next(
        e for e in provenance["atlases"]
        if e["manifest"] == "atlases/anchor_capacity/1187373bc4ed/manifest.yaml"
    )
    assert entry["artifacts"]["atlases/anchor_capacity/1187373bc4ed/grid.parquet"] == GRID_SHA256
    manifest = yaml.safe_load((ATLAS / "manifest.yaml").read_text())
    assert _sha256(TEMPLATE) == manifest["provenance"]["input_template_sha256"]


def test_every_grid_value_matches_hand_formula() -> None:
    pytest.importorskip("pyarrow")
    pd = pytest.importorskip("pandas")
    grid = pd.read_parquet(ATLAS / "grid.parquet")
    manifest = yaml.safe_load((ATLAS / "manifest.yaml").read_text())
    template = yaml.safe_load(TEMPLATE.read_text())["anchor_capacity"]["suction_anchor"]
    alpha = template["soil"]["alpha"]
    nc = template["soil"]["Nc"]
    t = template["caisson"]["wall_thickness_m"]
    assert (alpha, nc, t) == (0.65, 9.0, 0.04)

    axes = [a["grid"] for a in manifest["axes"]]
    assert list(grid.columns) == ["diameter_m", "length_m", "su_kpa", "capacity_kN"]
    assert len(grid) == 125
    expected_points = list(product(*axes))
    got_points = [tuple(r) for r in grid[["diameter_m", "length_m", "su_kpa"]].to_numpy()]
    assert got_points == expected_points

    for (d, length, su), cap in zip(expected_points, grid["capacity_kN"]):
        assert cap == pytest.approx(_hand_capacity(d, length, su, alpha, nc, t), rel=1e-12), (d, length, su)

    # Worked by hand in the module docstring: 440*pi kN.
    assert grid["capacity_kN"].iloc[0] == pytest.approx(440.0 * math.pi, rel=1e-12)
    assert grid["capacity_kN"].iloc[0] == pytest.approx(1382.300768, abs=1e-6)
    # Last row, D 8 m, L 30 m, Su 100 kPa: plug = 0.65*100*pi*8*30 + 9*100*pi/4*64
    # = 15600*pi + 14400*pi = 30000*pi = 94247.779608 kN.
    assert grid["capacity_kN"].iloc[-1] == pytest.approx(30000.0 * math.pi, rel=1e-12)
