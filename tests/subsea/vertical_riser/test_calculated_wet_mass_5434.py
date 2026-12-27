"""Calculated-weight joints: flooded submerged mass in kg/m (#5434).

21 in x 0.875 in steel joint, rho_s = 7850 kg/m3 (synthetic), sea water
1025 kg/m3. The stack-up adds only the contents' weight in excess of sea
water, so the joint's wet mass is on the flooded basis: the wall's
displacement rho * pi/4 * (OD^2 - ID^2) is subtracted.
"""

import ast
import math
from pathlib import Path

import pytest

from digitalmodel.common import validate

SOURCE = (Path(__file__).resolve().parents[3]
          / "src/digitalmodel/subsea/vertical_riser/vertical_riser_components.py")
OD, WT, RHO = 21 * 0.0254, 0.875 * 0.0254, 1025.0
ID = OD - 2 * WT
DRY = 7850 * math.pi / 4 * (OD**2 - ID**2)


@pytest.fixture(scope="module")
def riser_class():
    tree = ast.parse(SOURCE.read_text(encoding="utf-8"))
    definition = next(n for n in tree.body
                      if isinstance(n, ast.ClassDef) and n.name == "VerticalRiser")
    namespace = {"math": math, "validate": validate}
    exec(compile(ast.Module(body=[definition], type_ignores=[]), str(SOURCE), "exec"),
         namespace)
    return namespace["VerticalRiser"]


def test_flooded_wet_mass_subtracts_the_wall_displacement_in_kg_per_m(riser_class):
    assert DRY == pytest.approx(280.18, abs=0.01)
    wet = riser_class.calculated_wet_mass_per_length(DRY, OD, ID, RHO)
    assert wet == pytest.approx(DRY - RHO * math.pi / 4 * (OD**2 - ID**2), rel=1e-12)
    # Before #5434: 280.18 - 1025 * pi/4 * OD^2 / 1000 * 9.81 = 277.93 kg/m.
    assert wet == pytest.approx(243.59, abs=0.01)


def test_calculated_and_measured_branches_share_the_flooded_basis(riser_class):
    """The measured branch recovers D from (dry - wet) = rho * pi/4 * (D^2 - ID^2)."""
    wet = riser_class.calculated_wet_mass_per_length(DRY, OD, ID, RHO)
    recovered = math.sqrt((DRY - wet) * 4 / math.pi / RHO + ID**2)
    assert recovered == pytest.approx(OD, rel=1e-12)


@pytest.mark.parametrize("rho_fluid", [1025.0, 1200.0])
def test_stack_up_in_service_mass_is_the_physical_submerged_mass(riser_class, rho_fluid):
    """Stack-up: wet + contents excess over sea water = dry + contents - outer displacement."""
    wet = riser_class.calculated_wet_mass_per_length(DRY, OD, ID, RHO)
    stack_up = wet + math.pi / 4 * ID**2 * (rho_fluid - RHO)
    physical = DRY + rho_fluid * math.pi / 4 * ID**2 - RHO * math.pi / 4 * OD**2
    assert stack_up == pytest.approx(physical, rel=1e-12)
