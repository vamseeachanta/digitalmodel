"""Suction caisson installation in clay, DNV-RP-E303 (2005) Appendix A (#7318)."""

import datetime
import importlib

import numpy as np
import pytest

from digitalmodel.geotechnical.anchor_cases import load_anchor_methods
from digitalmodel.geotechnical.suction_caisson_installation import (
    suction_caisson_installation,
)

# D = 5 m, t = 0.025 m (Di = 4.95 m), z = 10 m, su_dss = 20 kPa, su_tip = 30 kPa,
# alpha = 0.5, Nc = 7.5 (A-1) and 9 (A-3), gamma' = 6 kN/m3, W' = 500 kN.
BASE = dict(diameter_m=5.0, wall_thickness_m=0.025, penetration_m=10.0,
            su_dss_avg_kpa=20.0, su_tip_avg_kpa=30.0, alpha=0.5, nc_tip=7.5,
            nc_heave=9.0, submerged_unit_weight_kn_m3=6.0, submerged_weight_kn=500.0)


def run(**changes):
    return suction_caisson_installation(**{**BASE, **changes})


def test_hand_worked_case():
    r = run()
    # A_wall = pi*(5 + 4.95)*10 = 99.5 pi; side = 99.5 pi * 0.5 * 20 = 995 pi.
    assert r.side_shear_kn == pytest.approx(3125.8846903, rel=1e-9)
    # A_tip = pi/4*(25 - 24.5025) = 0.124375 pi; tip = (7.5*30 + 6*10) * A_tip
    # = 285 * 0.124375 pi = 35.446875 pi.
    assert r.tip_resistance_kn == pytest.approx(111.3596421, rel=1e-9)
    # Q = (995 + 35.446875) pi = 1030.446875 pi.
    assert r.penetration_resistance_kn == pytest.approx(3237.2443324, rel=1e-9)
    # A_in = 6.125625 pi = 19.2442185; (3237.2443324 - 500) / 19.2442185.
    assert r.required_underpressure_kpa == pytest.approx(142.2372300, rel=1e-9)
    # 9 * (2/3) * 30 + 0.5 * 20 * 49.5 / 6.125625 = 180 + 495/6.125625
    # = 180 + 80.8080808 = 25820/99.
    assert r.allowable_underpressure_kpa == pytest.approx(25820 / 99, rel=1e-9)
    assert r.allowable_underpressure_kpa == pytest.approx(260.8080808, rel=1e-9)
    assert r.within_allowable is True
    assert r.plug_heave_m == pytest.approx(1.24375 / 6.125625, rel=1e-12)
    assert "Appendix A" in r.reference


def test_self_weight_depth_halves_its_heave_and_edge_counts_as_on_it():
    z = 0.1 + 0.1 + 0.1  # 0.30000000000000004, built the way callers add steps
    full = run(penetration_m=0.3, self_weight_penetration_m=z)
    none = run(penetration_m=0.3)
    assert full.plug_heave_m == pytest.approx(0.5 * none.plug_heave_m, rel=1e-12)
    with pytest.raises(ValueError):
        run(penetration_m=0.3, self_weight_penetration_m=0.31)


def test_nc_heave_range_edges():
    low = sum([0.1] * 62)  # 6.199999999999996
    assert run(nc_heave=low).allowable_underpressure_kpa == pytest.approx(
        run(nc_heave=6.2).allowable_underpressure_kpa, rel=1e-12)
    run(nc_heave=9.0)
    for bad in (6.19, 9.01):
        with pytest.raises(ValueError):
            run(nc_heave=bad)


def test_alpha_edges():
    run(alpha=sum([0.1] * 10))
    run(alpha=1.0 + 1e-12)
    for bad in (0.0, 1.01):
        with pytest.raises(ValueError):
            run(alpha=bad)


def test_required_equal_to_allowable_is_within():
    # A weak tip (5 kPa) lowers the allowable value below Q / A_in.
    r = run(su_tip_avg_kpa=5.0)
    a_in = np.pi / 4.0 * 4.95 ** 2
    weight = r.penetration_resistance_kn - r.allowable_underpressure_kpa * a_in
    assert weight > 0.0
    assert run(su_tip_avg_kpa=5.0, submerged_weight_kn=weight).within_allowable is True
    assert run(su_tip_avg_kpa=5.0, submerged_weight_kn=weight - 1.0).within_allowable is False


def test_weight_alone_penetrates_and_zero_weights_accepted():
    assert run(submerged_weight_kn=1e5).required_underpressure_kpa < 0.0
    r = run(submerged_weight_kn=0.0, submerged_unit_weight_kn_m3=0.0)
    assert r.tip_resistance_kn == pytest.approx(225.0 * 0.124375 * np.pi, rel=1e-12)


def test_wall_must_leave_an_inner_diameter():
    t = 0.04
    run(diameter_m=15 * t, wall_thickness_m=t)
    for d in (2 * t, 0.04 + 0.04):
        with pytest.raises(ValueError):
            run(diameter_m=d, wall_thickness_m=t)


def test_numpy_integer_inputs_match_floats():
    r = run(diameter_m=np.int32(5), penetration_m=np.int64(10), nc_heave=np.int32(9))
    assert r == run()


@pytest.mark.parametrize("name", sorted(BASE) + ["self_weight_penetration_m"])
@pytest.mark.parametrize("bad", [
    True, np.bool_(False), float("nan"), float("inf"), None, 1 + 0j, "5", "",
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_every_input_refuses_non_real_values(name, bad):
    with pytest.raises((TypeError, ValueError)):
        run(**{name: bad})


def test_register_row_points_at_this_function():
    row = load_anchor_methods()["suction_caisson_installation"]
    assert row["status"] == "implemented" and row["source_id"] == "dnv_rp_e303"
    assert row["locator"] == "Appendix A, Eq. (A-1), (A-2), (A-3), Section A2.4"
    module, _, func = row["implementation"].rpartition(".")
    assert getattr(importlib.import_module(module), func) is suction_caisson_installation
