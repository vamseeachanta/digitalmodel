"""critical_current_velocity applies the same tension stability guard as screen_member."""
from dataclasses import replace

import pytest

from digitalmodel.subsea.viv_analysis import STEEL_CARBON, TubularMember, VIVScreening


@pytest.fixture(params=["canonical", "legacy"])
def boundary_models(request):
    from digitalmodel.subsea.viv_analysis import models as canonical
    from digitalmodel.viv_analysis import models as legacy

    return canonical if request.param == "canonical" else legacy


def _tension_member(boundary_models, top_tension):
    # 50 m x 0.5 m OD x 0.025 m WT steel; E 207 GPa, 7850 kg/m3, Ca 1 in 1025 kg/m3.
    member = TubularMember('uniform-tube', 50.0, 0.5, 0.025, STEEL_CARBON)
    return replace(
        member,
        boundary_condition=boundary_models.BoundaryCondition.TENSION_CONTROLLED,
        top_tension=top_tension,
    )


def test_critical_velocity_rejects_unstable_tension(boundary_models):
    # Submerged weight 898.57 N/m over 50 m: bottom tension 100 - 44,928.36 = -44,828.36 N.
    # Without the guard the string frequency sqrt(100/494.1136)/100 = 0.0044987 Hz
    # yields V_crit = 5 * 0.0044987 * 0.5 = 0.011247 m/s.
    member = _tension_member(boundary_models, 100.0)
    screen = VIVScreening()
    with pytest.raises(ValueError) as from_screen:
        screen.screen_member(member, 1.5)
    with pytest.raises(ValueError) as from_critical:
        screen.critical_current_velocity(member, vr_target=5.0)
    assert str(from_critical.value) == str(from_screen.value)


def test_critical_velocity_keeps_stable_tension(boundary_models):
    # Bottom tension 1e6 - 44,928.36 = 955,071.64 N; f1 = sqrt(1e6/494.1136)/100
    # = 0.4498695388 Hz; V_crit = 5 * 0.4498695388 * 0.5 = 1.1246738471 m/s.
    member = _tension_member(boundary_models, 1e6)
    velocity = VIVScreening().critical_current_velocity(member, vr_target=5.0)
    assert velocity == pytest.approx(1.1246738471, rel=1e-9)
