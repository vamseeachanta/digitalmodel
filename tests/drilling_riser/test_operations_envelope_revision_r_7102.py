"""Report revision R of the drilling_riser module report: input checks of the
operations-envelope joint type and current profile shape (#7102).

F44: ``JointType`` checked no input, so a 0.5 m joint with a 0.3 m wall had a
negative inner diameter and a positive bore area, and a NaN, infinite, negative
or boolean property reached the tension budget and the beam model. F45:
``CurrentProfileShape`` checked that depths increase with ``b <= a``, which a
NaN passes, and did not check the ratios. Each now raises ValueError.
"""

import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.operations_envelope import CurrentProfileShape, JointType
from digitalmodel.drilling_riser.operations_generic import generic_current

ARGS = ("foam", 0.5334, 0.022225, 480.0, 1.2446, 1.0)
FIELDS = ("outer_diameter_m", "wall_thickness_m", "dry_mass_kg_m", "drag_diameter_m",
          "drag_coefficient")


def joint(**overrides):
    kwargs = dict(zip(("name",) + FIELDS, ARGS))
    kwargs.update(overrides)
    return JointType(**kwargs)


def test_valid_joint_unchanged():
    j = joint(foam_lift_fraction=0.9, auxiliary_bore_area_m2=0.0286)
    inner = 0.5334 - 2 * 0.022225
    assert j.inner_diameter_m == pytest.approx(inner, rel=1e-15)
    assert j.bore_area_m2 == pytest.approx(math.pi / 4 * inner**2, rel=1e-15)


def test_numpy_scalars_accepted():
    j = joint(outer_diameter_m=np.float64(0.5334), drag_coefficient=np.float64(1.0))
    assert j.outer_diameter_m == pytest.approx(0.5334)


def test_zero_drag_coefficient_and_lift_and_bore_accepted():
    j = joint(drag_coefficient=0.0, foam_lift_fraction=0.0, auxiliary_bore_area_m2=0.0)
    assert j.drag_coefficient == 0.0


def test_thick_wall_refused():
    # Revision Q: inner diameter -0.100 m, bore area 0.007854 m^2 accepted.
    with pytest.raises(ValueError, match="wall_thickness_m"):
        joint(outer_diameter_m=0.5, wall_thickness_m=0.3, drag_diameter_m=0.5)


def test_solid_section_refused():
    with pytest.raises(ValueError, match="wall_thickness_m"):
        joint(outer_diameter_m=0.5, wall_thickness_m=0.25)


@pytest.mark.parametrize("field", FIELDS[:4] + ("smys_pa", "youngs_modulus_pa",
                                                 "steel_density_kg_m3"))
@pytest.mark.parametrize("value", [0.0, -1.0, math.nan, math.inf, True, "1"])
def test_positive_fields_refuse_bad_values(field, value):
    with pytest.raises(ValueError, match=field):
        joint(**{field: value})


@pytest.mark.parametrize("field", ("drag_coefficient", "foam_lift_fraction",
                                   "auxiliary_bore_area_m2"))
@pytest.mark.parametrize("value", [-0.1, math.nan, math.inf, False])
def test_non_negative_fields_refuse_bad_values(field, value):
    with pytest.raises(ValueError, match=field):
        joint(**{field: value})


@pytest.mark.parametrize("column, values", [
    ("ratios", [[], []]), ("ratios", [[1.0], [0.5]]), ("depths_m", [[0.0], [10.0]]),
])
def test_profile_columns_are_vectors(column, values):
    profile = {"depths_m": [0.0, 10.0], "ratios": [1.0, 0.5], column: values}
    with pytest.raises(ValueError, match=column):
        generic_current({"current_profiles": {"s": profile}}, "s")


def test_valid_profile_unchanged():
    shape = CurrentProfileShape("s", (0.0, 100.0), (1.0, 0.5))
    assert shape.ratio(50.0) == pytest.approx(0.75)
    assert shape.ratio(-1.0) == 0.0


@pytest.mark.parametrize("depths", [(0.0, math.nan), (math.nan, 10.0), (0.0, math.inf),
                                    (0.0, True), (0.0, "10")])
def test_profile_refuses_non_finite_depths(depths):
    # Revision Q: (0.0, nan) gave a ratio of nan at 10 m.
    with pytest.raises(ValueError, match="depths_m"):
        CurrentProfileShape("c", depths, (1.0, 0.5))


@pytest.mark.parametrize("ratios", [(1.0, math.nan), (math.inf, 0.5), (1.0, True)])
def test_profile_refuses_non_finite_ratios(ratios):
    with pytest.raises(ValueError, match="ratios"):
        CurrentProfileShape("c", (0.0, 10.0), ratios)


def test_profile_still_refuses_non_increasing_depths():
    with pytest.raises(ValueError, match="increase"):
        CurrentProfileShape("bad", (0.0, 0.0), (1.0, 1.0))
