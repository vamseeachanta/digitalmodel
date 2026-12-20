"""Calculated-weight joints: submerged mass in kg/m (#5434).

21 in x 0.875 in steel joint: dry mass rho_s * pi/4 * (OD^2 - ID^2) with
rho_s = 7850 kg/m3 (synthetic), displaced mass 1025 * pi/4 * OD^2.
"""

import ast
import math
from pathlib import Path

import pytest

SOURCE = (Path(__file__).resolve().parents[3]
          / "src/digitalmodel/subsea/vertical_riser/vertical_riser_components.py")


@pytest.fixture(scope="module")
def riser_class():
    tree = ast.parse(SOURCE.read_text(encoding="utf-8"))
    definition = next(n for n in tree.body
                      if isinstance(n, ast.ClassDef) and n.name == "VerticalRiser")
    namespace = {"math": math}
    exec(compile(ast.Module(body=[definition], type_ignores=[]), str(SOURCE), "exec"),
         namespace)
    return namespace["VerticalRiser"]


def test_calculated_wet_mass_subtracts_displaced_mass_in_kg_per_m(riser_class):
    od, wt = 21 * 0.0254, 0.875 * 0.0254
    dry = 7850 * math.pi / 4 * (od**2 - (od - 2 * wt) ** 2)
    displaced = 1025 * math.pi / 4 * od**2
    assert dry == pytest.approx(280.18, abs=0.01)
    assert displaced == pytest.approx(229.04, abs=0.01)
    wet = riser_class.calculated_wet_mass_per_length(dry, od, 1025)
    assert wet == pytest.approx(dry - displaced, rel=1e-12)
    # Before #5434: 280.18 - 229.04 / 1000 * 9.81 = 277.93 kg/m.
    assert wet == pytest.approx(51.14, abs=0.01)


def test_calculated_and_measured_branches_share_kg_per_m(riser_class):
    """The measured branch derives the buoyancy diameter from (dry - wet)/rho in kg/m."""
    od = 0.5
    wet = riser_class.calculated_wet_mass_per_length(300.0, od, 1025)
    recovered = math.sqrt((300.0 - wet) * 4 / math.pi / 1025)
    assert recovered == pytest.approx(od, rel=1e-12)
