"""Required wall for DNV propagation buckling (aceengineer-website#1005).

The required wall inverts Eq. 5.16 of DNV-OS-F101 (2013) Sec. 5 D501 at
utilisation 1: ``(pe - pmin) = 35 fy alpha_fab (t2 / D)^2.5 / (gamma_m gamma_SC)``
gives ``t2 = D ((pe - pmin) gamma_m gamma_SC / (35 fy alpha_fab))^(1 / 2.5)``.
Expected values come from that closed form by hand and from the issue #5057
worked case already pinned for ``propagation_pressure``.
"""

import math
import warnings

import pytest

from digitalmodel.code_checks.dnv_os_f101 import (
    PropagationRequiredWall,
    PropagationValidityWarning,
    propagation_check,
    propagation_required_wall,
)

# Issue #5057 worked case: D 0.3239 m, t 15.900 mm, fy 450 MPa, seamless.
_D_M = 0.3239
_T_M = 0.0159
_FY = 450.0


def test_required_wall_recovers_the_5057_wall_at_its_own_resistance():
    # Ppr = 8.409 MPa at t = 15.900 mm; resistance Ppr / (1.15 x 1.14) = 6.414 MPa.
    resistance = propagation_check(0.0, _D_M, _T_M, _FY).propagation_resistance
    assert resistance == pytest.approx(6.414212, rel=1e-6)
    res = propagation_required_wall(resistance, _D_M, _FY)
    assert isinstance(res, PropagationRequiredWall)
    assert res.t2_required == pytest.approx(_T_M, rel=1e-12)
    assert res.nominal_wall_required == pytest.approx(_T_M, rel=1e-12)


def test_required_wall_closed_form_by_hand():
    # D 500 mm, fy 400 MPa, seamless, 10 MPa net, gamma_m 1.15, gamma_SC 1.14:
    # t2 = 500 x (10 x 1.311 / 14000)^0.4 = 30.730 mm, D/t2 = 16.27 (in range).
    res = propagation_required_wall(10.0, 500.0, 400.0)
    assert res.t2_required == pytest.approx(30.729809, rel=1e-7)
    assert res.d_over_t == pytest.approx(16.270846, rel=1e-6)
    assert res.d_over_t_in_range is True
    check = propagation_check(10.0, 500.0, res.t2_required, 400.0)
    assert check.utilisation == pytest.approx(1.0, rel=1e-12)


def test_corrosion_allowance_is_added_to_t2():
    # Eq. 5.16 works on t2 = t - t_corr, so the nominal wall is t2 + t_corr.
    res = propagation_required_wall(10.0, 500.0, 400.0, corrosion_allowance=3.0)
    assert res.t2_required == pytest.approx(30.729809, rel=1e-7)
    assert res.nominal_wall_required == pytest.approx(33.729809, rel=1e-7)


def test_fabrication_factor_and_safety_class_enter_the_demand():
    base = propagation_required_wall(10.0, 500.0, 400.0)
    welded = propagation_required_wall(10.0, 500.0, 400.0, alpha_fab=0.93)
    high = propagation_required_wall(10.0, 500.0, 400.0, gamma_sc=1.26)
    assert welded.t2_required == pytest.approx(base.t2_required * (1 / 0.93) ** 0.4, rel=1e-12)
    assert high.t2_required == pytest.approx(base.t2_required * (1.26 / 1.14) ** 0.4, rel=1e-12)


def test_out_of_range_wall_is_flagged_with_a_warning():
    # 1 MPa on D 500 mm, fy 400 MPa: t2 = 12.2 mm, D/t2 = 41 (in range);
    # 0.5 MPa gives D/t2 = 54, outside 15 < D/t2 < 45.
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        assert propagation_required_wall(1.0, 500.0, 400.0).d_over_t_in_range is True
    with pytest.warns(PropagationValidityWarning, match="15 < D/t2 < 45"):
        res = propagation_required_wall(0.5, 500.0, 400.0)
    assert res.d_over_t_in_range is False
    assert res.d_over_t > 45.0


@pytest.mark.parametrize("p", [0.0, -1.0, math.nan, math.inf])
def test_no_positive_net_pressure_is_refused(p):
    with pytest.raises(ValueError, match="net_external_pressure"):
        propagation_required_wall(p, 500.0, 400.0)


@pytest.mark.parametrize(
    "kwargs, name",
    [
        ({"diameter": 0.0}, "diameter"),
        ({"f_y": -1.0}, "f_y"),
        ({"alpha_fab": math.nan}, "alpha_fab"),
        ({"gamma_m": 0.0}, "gamma_m"),
        ({"corrosion_allowance": -0.1}, "corrosion_allowance"),
    ],
)
def test_bad_inputs_are_refused(kwargs, name):
    args = {"net_external_pressure": 10.0, "diameter": 500.0, "f_y": 400.0, **kwargs}
    with pytest.raises(ValueError, match=name):
        propagation_required_wall(**args)


def test_demand_above_the_thick_wall_limit_is_refused():
    # A wall of D / 2 or more fills the section: no pipe carries this demand.
    with pytest.raises(ValueError, match="twice the wall"):
        propagation_required_wall(5000.0, 500.0, 400.0)
