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
