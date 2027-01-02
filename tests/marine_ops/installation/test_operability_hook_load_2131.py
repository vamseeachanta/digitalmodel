"""Opt-in structure-dependent hook-load criterion in compute_operability (#2131).

With ``added_mass_kg`` given, the Hs boundary also applies
``criteria.max_hook_load_factor`` to a fully submerged lift on a rigid wire:
DAF = 1 + hypot((M + A33) a_c, 0.5 rho C_D A_p v_c^2) / W_sub, with
a_c and v_c 1.8 x the significant crane-tip acceleration and velocity.
Without it the motion-only result is unchanged.
"""
from __future__ import annotations

import dataclasses
import datetime
import math

import numpy as np
import pytest

from digitalmodel.marine_ops.installation.crane_tip_motion import (
    crane_tip_raos,
    crane_tip_significant_acceleration,
    crane_tip_significant_velocity,
)
from digitalmodel.marine_ops.installation.operability import (
    compute_operability,
    submerged_hook_load_factor,
)


@pytest.fixture
def box(structure):
    """25 t, 6 x 4 x 3 m frame with 5 m3 displaced volume (fixture C_D 2)."""
    return dataclasses.replace(structure, displaced_volume_m3=5.0)


def test_hand_worked_factor(box):
    # W_air = 25000 * 9.80665 = 245166.25 N
    # W_sub = 245166.25 - 1025 * 9.80665 * 5 = 194907.16875 N
    # a_c = 1.8 * 0.5 = 0.9 m/s2; v_c = 1.8 * 0.3 = 0.54 m/s
    # F_M = (25000 + 20000) * 0.9 = 40500 N
    # F_D = 0.5 * 1025 * 2 * 24 * 0.54^2 = 7173.36 N
    # F_hyd = hypot(40500, 7173.36) = 41130.3671 N
    # DAF = 1 + 41130.3671 / 194907.16875 = 1.2110254
    daf = submerged_hook_load_factor(box, 0.5, 0.3, 20000.0)
    assert daf == pytest.approx(1.0 + math.hypot(40500.0, 7173.36) / 194907.16875, rel=1e-12)
    assert daf == pytest.approx(1.2110254, abs=1e-7)


def test_still_water_factor_is_one(box):
    assert submerged_hook_load_factor(box, 0.0, 0.0, 20000.0) == 1.0


@pytest.mark.parametrize("kw", [{}, {"added_mass_kg": None}])
def test_default_result_is_motion_only(vessel, box, criteria, tp_range, kw):
    result = compute_operability(vessel, box, criteria, tp_range, **kw)
    assert result.details["structure_dependent"] is False
    assert "hs_limits_hook_load" not in result.details


def test_boundary_moves_with_structure_mass(vessel, box, criteria, tp_range):
    tight = dataclasses.replace(criteria, max_hook_load_factor=1.05)
    limits = []
    for mass in (12500.0, 25000.0, np.int32(50000)):
        s = dataclasses.replace(box, mass_air_kg=mass)
        r = compute_operability(vessel, s, tight, tp_range, added_mass_kg=20000.0)
        assert r.details["structure_dependent"] is True
        assert "max_hook_load_factor" in r.details["criteria_applied"]
        assert "max_hook_load_factor" not in r.details["criteria_not_applied"]
        limits.append(r.details["hs_limits_hook_load"])
    # A lighter structure (less submerged weight) reaches the DAF limit sooner.
    assert np.all(limits[0] <= limits[1]) and np.any(limits[0] < limits[1])
    assert np.all(limits[1] <= limits[2]) and np.any(limits[1] < limits[2])


def test_hook_load_can_govern(vessel, box, criteria, tp_range):
    tight = dataclasses.replace(criteria, max_hook_load_factor=1.02)
    r = compute_operability(vessel, box, tight, tp_range, added_mass_kg=20000.0)
    assert r.governing_criterion == "hook_load_factor"
    np.testing.assert_array_equal(
        r.tp_limits_s,
        np.minimum.reduce([r.details[k] for k in (
            "hs_limits_heave", "hs_limits_velocity", "hs_limits_hook_load")]),
    )


def test_factor_on_the_limit_counts_as_within(vessel, box, criteria):
    """At the Hs grid point where DAF equals the limit, that Hs is accepted."""
    heave = crane_tip_raos(vessel)["heave"]["amplitude"][:, 0]
    hs = np.arange(0.1, 5.05, 0.1)[9]  # 1.0 m after ten 0.1 m steps, as the grid builds it
    a = crane_tip_significant_acceleration(heave, hs, 8.0, vessel.rao_frequencies)
    v = crane_tip_significant_velocity(heave, hs, 8.0, vessel.rao_frequencies)
    daf = submerged_hook_load_factor(box, a, v, 20000.0)
    on_edge = dataclasses.replace(
        criteria, max_hook_load_factor=daf,
        max_crane_tip_heave_m=99.0, max_crane_tip_velocity_m_s=99.0,
    )
    r = compute_operability(vessel, box, on_edge, np.array([8.0]), added_mass_kg=20000.0)
    assert r.details["hs_limits_hook_load"][0] == pytest.approx(1.0)
    assert r.governing_criterion == "hook_load_factor"


def test_buoyant_structure_refused(box):
    floating = dataclasses.replace(box, mass_air_kg=5000.0)  # 5 t < 5 m3 * 1.025 t/m3
    with pytest.raises(ValueError, match="submerged weight"):
        submerged_hook_load_factor(floating, 0.5, 0.3, 0.0)


BAD = [np.nan, np.inf, -1.0, True, np.bool_(True), "1", 1 + 0j,
       datetime.timedelta(1), datetime.datetime(2020, 1, 1),
       np.ma.masked_array([1.0], mask=[True])[0]]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("arg", ["acceleration", "velocity", "added_mass_kg", "rho_w_kg_m3"])
def test_factor_refuses_bad_inputs(box, arg, bad):
    kw = {"acceleration": 0.5, "velocity": 0.3, "added_mass_kg": 0.0, "rho_w_kg_m3": 1025.0}
    kw[arg] = bad
    with pytest.raises((TypeError, ValueError)):
        submerged_hook_load_factor(
            box, kw["acceleration"], kw["velocity"], kw["added_mass_kg"],
            rho_w_kg_m3=kw["rho_w_kg_m3"],
        )


@pytest.mark.parametrize("field,bad", [
    (f, b) for f in ("C_D", "A_projected_m2") for b in (np.nan, -1.0, True, "2")
] + [("C_D", None), ("A_projected_m2", 0.0)])  # None area means L * W
def test_factor_refuses_bad_structure_coefficients(box, field, bad):
    s = dataclasses.replace(box, **{field: bad})
    with pytest.raises((TypeError, ValueError)):
        submerged_hook_load_factor(s, 0.5, 0.3, 0.0)


@pytest.mark.parametrize("bad", [np.nan, -1.0, True, "2", None])
def test_compute_operability_refuses_bad_rho(vessel, box, criteria, tp_range, bad):
    with pytest.raises((TypeError, ValueError)):
        compute_operability(vessel, box, criteria, tp_range, added_mass_kg=0.0,
                            rho_w_kg_m3=bad)


@pytest.mark.parametrize("bad", [np.nan, -1.0, True, "2"])
def test_compute_operability_refuses_bad_added_mass(vessel, box, criteria, tp_range, bad):
    with pytest.raises((TypeError, ValueError)):
        compute_operability(vessel, box, criteria, tp_range, added_mass_kg=bad)
