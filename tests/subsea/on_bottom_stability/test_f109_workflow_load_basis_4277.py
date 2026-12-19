"""F109 workflow states its load basis and safety factor (#4277 items 42, 43).

Hand arithmetic for the audit wave u(t) = 2 sin(0.5 t) m/s, D = 0.5 m,
rho = 1000 kg/m3, Cd = Cm = Cl = 1 (bare pipe, no coating):
  drag(u=2)    = 0.5 x 1000 x 1 x 0.5 x 2^2          = 1000.000 N/m
  inertia(a=1) = 1000 x 1 x pi/4 x 0.5^2 x 1        =  196.350 N/m
  lift(u=2)    = 0.5 x 1000 x 1 x 0.5 x 2^2          = 1000.000 N/m
With amplitudes, |F_H(t)| <= drag(u_max) + inertia(a_max) = 1196.350 N/m,
which bounds both instantaneous samples (0, 1) and (2, 0) of the audit.
"""

import copy
import math

import pytest

from digitalmodel.subsea.pipeline.integrity_workflows import run_on_bottom_stability

_CFG = {
    "on_bottom_stability": {
        "pipe": {
            "od_steel_m": 0.5, "wt_steel_m": 0.02, "coating_thickness_m": 0.0,
            "rho_steel": 7850.0, "rho_coating": 0.0, "rho_contents": 0.0,
            "rho_seawater": 1000.0,
        },
        "metocean": {
            "water_velocity_m_s": 2.0, "water_acceleration_m_s2": 1.0,
            "load_basis": "peak_amplitudes",
        },
        "hydrodynamic": {"cd": 1.0, "cm": 1.0, "cl": 1.0},
        "soil": {"friction_coefficient": 0.5},
        "safety_factor": 1.1,
    }
}


def _run(**changes):
    cfg = copy.deepcopy(_CFG)
    obs = cfg["on_bottom_stability"]
    for key, value in changes.items():
        if key in obs["metocean"] or key == "load_basis":
            obs["metocean"][key] = value
        else:
            obs[key] = value
    return run_on_bottom_stability(cfg)["on_bottom_stability"]["result"]


def test_peak_amplitudes_bound_the_cycle_and_give_verdicts():
    result = _run()
    assert result["horizontal_load_N_m"] == pytest.approx(1000 + 250 * math.pi / 4, rel=1e-12)
    assert result["lift_load_N_m"] == pytest.approx(1000.0, rel=1e-12)
    assert result["load_basis"] == "peak_amplitudes"
    assert isinstance(result["is_laterally_stable"], bool)
    assert isinstance(result["is_vertically_stable"], bool)


def test_instantaneous_sample_reports_no_verdict():
    result = _run(load_basis="instantaneous", water_velocity_m_s=0.0)
    assert result["horizontal_load_N_m"] == pytest.approx(250 * math.pi / 4, rel=1e-12)
    assert result["lateral_utilization"] > 0.0
    assert result["is_laterally_stable"] is None
    assert result["is_vertically_stable"] is None


@pytest.mark.parametrize("basis", [None, "extreme", ""])
def test_unstated_or_unknown_load_basis_is_rejected(basis):
    cfg = copy.deepcopy(_CFG)
    if basis is None:
        del cfg["on_bottom_stability"]["metocean"]["load_basis"]
    else:
        cfg["on_bottom_stability"]["metocean"]["load_basis"] = basis
    with pytest.raises(ValueError, match="load_basis"):
        run_on_bottom_stability(cfg)


def test_negative_amplitude_is_rejected():
    with pytest.raises(ValueError, match="nonnegative"):
        _run(water_velocity_m_s=-2.0)


def test_safety_factor_has_no_silent_default():
    cfg = copy.deepcopy(_CFG)
    del cfg["on_bottom_stability"]["safety_factor"]
    with pytest.raises(ValueError, match="safety_factor is required"):
        run_on_bottom_stability(cfg)


def test_supplied_factor_changes_the_verdict_basis():
    # Utilisation scales linearly with gamma: 1.2 / 1.1 of the 1.1 result.
    u11 = _run()["lateral_utilization"]
    u12 = _run(safety_factor=1.2)["lateral_utilization"]
    assert u12 == pytest.approx(u11 * 1.2 / 1.1, rel=1e-12)
