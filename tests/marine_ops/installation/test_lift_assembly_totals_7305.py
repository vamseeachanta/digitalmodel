"""Assembly totals of a held multi-buoy lift structure: F01 Manifold block (#7305).

The comparator is a hand sum of the example's own inputs, written out here
without importing the code under test:

- mass: Main Buoy 0.001 te + 32 mud-mat buoys x 0.25 te + Processor 52 te
  + Block A 25 te + Block B 31.4 te + 24 roof buoys x 0.12 te = 119.281 te;
- displaced volume: 32 x 0.065625 + 24 x 0.013125 + Block B 8 m3
  + Processor pi/4 x 2^2 x (1.8 + 2 + 1.8) m3
  + Block A pi/4 x (2^2 x 0.5 + 2.5^2 x 0.5 + 2.5^2 x 0.5) m3.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    STANDARD_GRAVITY,
    assembly_totals,
)

ROOT = Path(__file__).resolve().parents[3]
MANIFOLD = ROOT / "docs/domains/orcaflex/examples/modular/F01/F01 Manifold block"

HAND_MASS_KG = (0.001 + 32 * 0.25 + 52 + 25 + 31.4 + 24 * 0.12) * 1000.0
HAND_VOLUME_M3 = (32 * 0.065625 + 24 * 0.013125 + 8.0
                  + math.pi / 4.0 * 2.0**2 * (1.8 + 2.0 + 1.8)
                  + math.pi / 4.0 * (2.0**2 * 0.5 + 2.5**2 * 0.5 + 2.5**2 * 0.5))


@pytest.fixture(scope="module")
def totals():
    return assembly_totals(MANIFOLD, "Main Buoy")


def test_manifold_mass_equals_hand_sum(totals):
    assert totals["mass_kg"] == pytest.approx(HAND_MASS_KG, rel=1e-12)
    assert totals["mass_kg"] == pytest.approx(119281.0, rel=1e-12)


def test_manifold_volume_equals_hand_sum(totals):
    assert totals["displaced_volume_m3"] == pytest.approx(HAND_VOLUME_M3, rel=1e-12)
    assert totals["displaced_volume_m3"] == pytest.approx(34.487, abs=5e-4)


def test_manifold_submerged_weight_closed_form(totals):
    expected = (HAND_MASS_KG - 1025.0 * HAND_VOLUME_M3) * STANDARD_GRAVITY
    assert totals["water_density_kg_m3"] == 1025.0
    assert totals["submerged_weight_n"] == pytest.approx(expected, rel=1e-12)


def test_manifold_component_counts(totals):
    assert totals["component_count"] == 60
    assert totals["components_by_type"] == {"Lumped buoy": 58, "Spar buoy": 2}
    names = [c["name"] for c in totals["components"]]
    assert names[0] == "Main Buoy"
    assert {"Processor", "Block A", "Block B"} <= set(names)
    assert totals["not_established"]


def test_rejects_unknown_parent():
    with pytest.raises(ValueError, match="no buoy named"):
        assembly_totals(MANIFOLD, "No Such Buoy")


def test_rejects_child_of_child(tmp_path):
    import shutil

    import yaml

    copy = tmp_path / "m"
    shutil.copytree(MANIFOLD, copy)
    path = copy / "includes" / "08_buoys.yml"
    data = yaml.safe_load(path.read_text(encoding="utf-8"))
    data["6DBuoys"][2]["Connection"] = data["6DBuoys"][1]["Name"]
    path.write_text(yaml.safe_dump(data), encoding="utf-8")
    with pytest.raises(ValueError, match="nested"):
        assembly_totals(copy, "Main Buoy")
