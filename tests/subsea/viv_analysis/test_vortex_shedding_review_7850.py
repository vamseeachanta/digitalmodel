"""Issue 7850 code review of VortexSheddingAnalyzer: findings F1 and F2."""
import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis import VortexSheddingAnalyzer
from digitalmodel.subsea.viv_analysis.models import (
    CurrentProfile, CurrentProfileType, FluidProperties, MaterialProperties,
    TubularMember,
)


def member():
    steel = MaterialProperties(youngs_modulus=207000.0, density=7850.0)
    return TubularMember(name="synthetic", length=50.0, outer_diameter=0.5,
                         wall_thickness=0.02, material=steel)


def test_profile_passes_surface_condition_to_automatic_strouhal():
    # F1: a rough member along a profile took the smooth St 0.20, not 0.21.
    analyzer = VortexSheddingAnalyzer(FluidProperties(kinematic_viscosity=1.0e-6))
    profile = CurrentProfile(CurrentProfileType.UNIFORM, surface_velocity=1.0)
    results = analyzer.analyze_with_profile(member(), profile, n_points=3,
                                            surface_condition="rough")
    assert [r.strouhal_number for r in results] == [0.21, 0.21, 0.21]
    assert results[0].shedding_frequency == pytest.approx(0.21 * 1.0 / 0.5, rel=1e-12)


@pytest.mark.parametrize("field", ["diameter", "velocity", "strouhal_number"])
@pytest.mark.parametrize("flag", [True, np.bool_(True)])
def test_shedding_frequency_refuses_booleans(field, flag):
    # F2: True was taken as 1 (St = 1 or D = 1 m) and gave a frequency.
    args = {"diameter": 0.5, "velocity": 1.0, "strouhal_number": 0.2, field: flag}
    with pytest.raises(ValueError, match="real number"):
        VortexSheddingAnalyzer().shedding_frequency(**args)


def test_linear_profile_cancels_to_still_water():
    profile = CurrentProfile(CurrentProfileType.LINEAR, 0.45, velocity_gradient=-0.009)
    results = VortexSheddingAnalyzer().analyze_with_profile(member(), profile, n_points=6)
    # V = 0.45 - 0.009 z, f = St V/D with the module's smooth St = 0.20.
    assert results[0].shedding_frequency == pytest.approx(0.18)
    assert results[-1].current_velocity == results[-1].shedding_frequency == 0.0
    profile.surface_velocity += 1e-12
    with pytest.raises(ValueError, match="below 1000"):
        VortexSheddingAnalyzer().analyze_with_profile(member(), profile, n_points=6)


@pytest.mark.parametrize("flag", [True, np.bool_(True)])
@pytest.mark.parametrize("field", [
    "surface_velocity", "velocity_gradient", "depth", "reference_depth",
    "power_exponent", "depths", "velocities",
])
def test_profile_rejects_boolean_before_arithmetic(field, flag):
    kind = CurrentProfileType.LINEAR
    if field in ("reference_depth", "power_exponent"):
        kind = CurrentProfileType.POWER_LAW
    if field in ("depths", "velocities"):
        kind = CurrentProfileType.CUSTOM
    profile = CurrentProfile(kind, 1.0, velocity_gradient=-0.01,
                             depths=[0, 50], velocities=[0.5, 1.5])
    if field == "depth":
        with pytest.raises(ValueError, match="depth"):
            profile.velocity_at_depth(flag)
    else:
        setattr(profile, field, [0, flag] if kind == CurrentProfileType.CUSTOM else flag)
        with pytest.raises(ValueError, match=field):
            VortexSheddingAnalyzer().analyze_with_profile(member(), profile, n_points=6)


def test_reynolds_threshold_from_decimal_inputs():
    analyzer = VortexSheddingAnalyzer()
    tube = member()
    tube.outer_diameter = 0.020
    tube.wall_thickness = 0.002
    # Re = 0.0595 * 0.020 / 1.19e-6 = 1000, smooth St = 0.20.
    result = analyzer.analyze_member(tube, 0.0595)
    assert result.shedding_frequency == pytest.approx(0.595)
    with pytest.raises(ValueError, match="below 1000"):
        analyzer.analyze_member(tube, 0.059499999)
