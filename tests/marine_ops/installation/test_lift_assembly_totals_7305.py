"""Assembly totals of a held multi-buoy lift structure: F01 Manifold block (#7305).

The comparator is a hand sum of the example's own inputs, written out here
without importing the code under test:

- mass: Main Buoy 0.001 te + 32 mud-mat buoys x 0.25 te + Processor 52 te
  + Block A 25 te + Block B 31.4 te + 24 roof buoys x 0.12 te = 119.281 te;
- displaced volume: 32 x 0.065625 + 24 x 0.013125 + Block B 8 m3
  + Processor pi/4 x 2^2 x (1.8 + 2 + 1.8) m3
  + Block A pi/4 x (2^2 x 0.5 + 2.5^2 x 0.5 + 2.5^2 x 0.5) m3.

These are the buoy sums (``buoy_totals``). The whole assembly adds the 30
framework tubes with both ends on the Main Buoy (#7665 after-merge read):
Steel Tube (OD 0.3, ID 0.295 m) 38.164 m and Steel Tube#2 (OD 0.2,
ID 0.195 m) 59.170 m, steel 7.85 te/m3, flooded with 1.025 te/m3:

- steel 7850 x pi/4 x (0.002975 x 38.164 + 0.001975 x 59.170) = 1420.49 kg;
- contents 1025 x pi/4 x (0.087025 x 38.164 + 0.038025 x 59.170) = 4484.97 kg;
- displaced pi/4 x (0.09 x 38.164 + 0.04 x 59.170) = 4.55653 m3.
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
TUBE_M, TUBE2_M = 3.5 * 4 + 3.0 * 4 + 3.041 * 4, 3.0 * 12 + 3.041 * 2 + 4.272 * 4
HAND_STEEL_KG = 7850.0 * math.pi / 4.0 * ((0.3**2 - 0.295**2) * TUBE_M + (0.2**2 - 0.195**2) * TUBE2_M)
HAND_CONTENTS_KG = 1025.0 * math.pi / 4.0 * (0.295**2 * TUBE_M + 0.195**2 * TUBE2_M)
HAND_LINE_VOLUME_M3 = math.pi / 4.0 * (0.3**2 * TUBE_M + 0.2**2 * TUBE2_M)


@pytest.fixture(scope="module")
def totals():
    return assembly_totals(MANIFOLD, "Main Buoy")


def test_manifold_mass_equals_hand_sum(totals):
    assert totals["buoy_totals"]["mass_kg"] == pytest.approx(HAND_MASS_KG, rel=1e-12)
    assert totals["buoy_totals"]["mass_kg"] == pytest.approx(119281.0, rel=1e-12)
    expected = HAND_MASS_KG + HAND_STEEL_KG + HAND_CONTENTS_KG
    assert totals["mass_kg"] == pytest.approx(expected, rel=1e-12)
    assert totals["mass_kg"] == pytest.approx(125186.5, abs=0.05)


def test_manifold_volume_equals_hand_sum(totals):
    assert totals["buoy_totals"]["displaced_volume_m3"] == pytest.approx(HAND_VOLUME_M3, rel=1e-12)
    assert totals["buoy_totals"]["displaced_volume_m3"] == pytest.approx(34.487, abs=5e-4)
    expected = HAND_VOLUME_M3 + HAND_LINE_VOLUME_M3
    assert totals["displaced_volume_m3"] == pytest.approx(expected, rel=1e-12)
    assert totals["displaced_volume_m3"] == pytest.approx(39.044, abs=5e-4)


def test_manifold_submerged_weight_closed_form(totals):
    buoys = (HAND_MASS_KG - 1025.0 * HAND_VOLUME_M3) * STANDARD_GRAVITY
    assert totals["water_density_kg_m3"] == 1025.0
    assert totals["buoy_totals"]["submerged_weight_n"] == pytest.approx(buoys, rel=1e-12)
    expected = (HAND_MASS_KG + HAND_STEEL_KG + HAND_CONTENTS_KG
                - 1025.0 * (HAND_VOLUME_M3 + HAND_LINE_VOLUME_M3)) * STANDARD_GRAVITY
    assert totals["submerged_weight_n"] == pytest.approx(expected, rel=1e-12)
    assert totals["submerged_weight_n"] == pytest.approx(835196.8, abs=0.5)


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
