"""API RP 2A 21st-edition curves X and X', and corrected labels (#6021).

Sources: ABS Fatigue Assessment Guide (March 2018), Section 3, 5.3.2, 5.3.3,
Table 5 and Eq. 3.2 (A, m, endurance, conditions); Journal of Sustainable
Construction 1(1) 2021, Table 1 (rounded reference points; no A). Expected values are worked by hand from N = A / S**m.
"""

import math
import re

import numpy as np
import pytest

from digitalmodel.fatigue.sn_library import (
    UnconfirmedSNCurveError,
    get_catalog,
    get_library_curve,
    summary_table,
)
from digitalmodel.fatigue.sn_library_api import calculate_endurance, get_curve

X_ID = "API-RP-2A:X-21st:air"
XP_ID = "API-RP-2A:X'-21st:air"


@pytest.mark.parametrize(
    "curve_id,a,m,stress,expected",
    [
        # X: 100**4.38 = 10**8.760000 = 5.754399e8;
        #    1.15e15 / 5.754399e8 = 1.998471e6 (Table 1: 100 MPa at 2e6)
        (X_ID, 1.15e15, 4.38, 100.0, 1.998471e6),
        # X at the tabulated endurance stress: 35**4.38 = 10**6.763018
        #    = 5.794528e6; 1.15e15 / 5.794528e6 = 1.984631e8 (about 2e8)
        (X_ID, 1.15e15, 4.38, 35.0, 1.984631e8),
        # X': 79**3.74 = 10**7.097125 = 1.250620e7;
        #    2.5e13 / 1.250620e7 = 1.999009e6 (Table 1: 79 MPa at 2e6)
        (XP_ID, 2.50e13, 3.74, 79.0, 1.999009e6),
        # X' at 23 MPa: 23**3.74 = 10**5.092862 = 1.238403e5;
        #    2.5e13 / 1.238403e5 = 2.018728e8 (about 2e8)
        (XP_ID, 2.50e13, 3.74, 23.0, 2.018728e8),
    ],
)
def test_api_x_worked_cases(curve_id, a, m, stress, expected):
    rec = get_library_curve(curve_id)
    assert rec.m1 == m
    assert 10**rec.log_a1 == pytest.approx(a, rel=1e-12, abs=0)
    assert rec.cycles(stress) == pytest.approx(expected, rel=1e-6, abs=0)
    assert calculate_endurance(get_curve(curve_id), stress) == pytest.approx(
        expected, rel=1e-6, abs=0
    )


def test_api_x_single_slope_without_cut_off():
    # Below the tabulated 35 MPa the curve keeps m = 4.38 (no cut-off is
    # applied, which is conservative): 10 MPa gives 1.15e15 / 10**4.38
    # = 1.15e15 / 23988.33 = 4.794e10, finite.
    rec = get_library_curve(X_ID)
    assert rec.m2 is None and rec.endurance_limit is None
    assert rec.switch_stress is None
    assert rec.cycles(10.0) == pytest.approx(1.15e15 / 10**4.38, rel=1e-12, abs=0)
    assert math.isfinite(rec.cycles(10.0))


def test_api_x_thickness_and_edition():
    x, xp = get_library_curve(X_ID), get_library_curve(XP_ID)
    assert (x.thickness_ref, x.thickness_exponent) == (25.0, 0.25)
    assert (xp.thickness_ref, xp.thickness_exponent) == (16.0, 0.25)
    for rec in (x, xp):
        assert rec.standard == "API RP 2A"
        assert "21st edition" in rec.standard_edition
        assert "2014" not in rec.standard_edition
        assert "Table 5" in rec.source and "Table 1" in rec.source
        assert rec.unconfirmed is None
        # The tabulated limits and their conditions are recorded in the note.
        assert "2e8" in rec.note and "cathodic protection" in rec.note


@pytest.mark.parametrize("dtype", [np.int32, np.int64, np.float32])
def test_api_x_numpy_inputs(dtype):
    rec = get_library_curve(X_ID)
    s = np.array([100, 50, 0, -5], dtype=dtype)
    with pytest.raises(ValueError, match="stress_range"):
        rec.cycles(s)
    n = rec.cycles(s[:3])
    assert n[0] == pytest.approx(1.998471e6, rel=1e-6, abs=0)
    # 50**4.38 = 10**7.441489 = 2.763685e7; 1.15e15 / 2.763685e7 = 4.161110e7
    assert n[1] == pytest.approx(4.161110e7, rel=1e-6, abs=0)
    assert np.isinf(n[2])
    assert rec.cycles(np.int32(100)) == pytest.approx(1.998471e6, rel=1e-6, abs=0)


def test_classification_stays_unique():
    # A search by standard, class and environment finds one record, so the
    # new curves take their own class and the old X / X' rows stay refused.
    keys = [(c.standard, c.curve_class, c.environment) for c in get_catalog().curves]
    assert len(keys) == len(set(keys))
    assert get_library_curve(X_ID).curve_class == "X-21st"


def test_api_x_summary_rows_carry_no_endurance_value():
    rows = {r["curve_id"]: r for r in summary_table()}
    for cid in (X_ID, XP_ID):
        assert rows[cid]["endurance_limit"] is None
        assert rows[cid]["unconfirmed"] is None


@pytest.mark.parametrize("cls,new_id", [("X", X_ID), ("X'", XP_ID)])
def test_old_x_ids_still_refuse_and_name_the_replacement(cls, new_id):
    # The old rows held log a 15.01 / 13.28 and "endurance" 14.5 / 10.3, so
    # the old ids stay withdrawn. 14.5 ksi is the X reference (100 MPa); the
    # X' reference is 11.4 ksi (79 MPa): 10.3 * 6.894757 = 71.016 MPa, while
    # 79 / 6.894757 = 11.458 ksi, so 10.3 is not the X' reference.
    old = f"API-RP-2A:{cls}:air"
    with pytest.raises(UnconfirmedSNCurveError, match=re.escape(new_id)):
        get_library_curve(old)


def test_withdrawn_x_prime_reference_is_11_4_ksi():
    with pytest.raises(UnconfirmedSNCurveError) as err:
        get_library_curve("API-RP-2A:X':air")
    msg = str(err.value)
    assert "11.4 ksi (79 MPa)" in msg
    assert "origin of 10.3 is not established" in msg
    assert "14.5 / 10.3 are the reference stresses" not in msg


def test_api_x_source_attributes_a_to_abs_and_points_to_arianta():
    src = get_library_curve(X_ID).source
    assert "Arianta" in src and "does not list A" in src
    assert "100 MPa (X) and 79 MPa (X')" in src


def test_api_x_notes_state_the_weld_conditions():
    x, xp = get_library_curve(X_ID).note, get_library_curve(XP_ID).note
    # ABS 5.3.3: X needs profile control and 100 percent MPI of the weld.
    assert "magnetic particle inspection of 100 percent of the weld" in x
    assert "branch thickness" in x
    # ABS 5.3.2: X' needs a basic standard flat profile.
    assert "basic standard flat profile" in xp and "branch thickness" in xp


def test_x_or_x_prime_choice_reverses_a_life_check():
    # 15 mm branch (below both reference thicknesses), 100 MPa:
    # X:  1.15e15 / 100**4.38 = 1.15e15 / 5.754399e8 = 1,998,471 cycles
    # X': 2.50e13 / 100**3.74 = 2.50e13 / 3.019952e7 =   827,828 cycles
    # A demand of 1e6 cycles passes on X and fails on X', so the note's
    # weld conditions decide the result.
    n_x = get_library_curve(X_ID).cycles(100.0)
    n_xp = get_library_curve(XP_ID).cycles(100.0)
    assert n_x == pytest.approx(1998470.953, rel=1e-9, abs=0)
    assert n_xp == pytest.approx(827827.804, rel=1e-9, abs=0)
    assert n_xp < 1e6 < n_x


@pytest.mark.parametrize("cls", ["E", "ET", "K", "K2"])
def test_2014_labelled_rows_state_the_label_is_contradicted(cls):
    rec = next(c for c in get_catalog().curves if c.curve_id == f"API-RP-2A:{cls}:air")
    assert "Section 8" in rec.source and "WJ and CJ" in rec.source
    assert "AWS D1.1" in rec.source
    # BSEE project 792 Fig. 8.5 lists E, ET, K1 and K2; no standalone K.
    assert "E, ET and K2" in rec.source and "no standalone K" in rec.source
    assert "remain unverified" in rec.source
    assert "no public source" not in rec.source
    with pytest.raises(UnconfirmedSNCurveError, match="2014.*API-RP-2A:WJ:air"):
        rec.cycles(50.0)


@pytest.mark.parametrize("cls", ["Welded-63", "Welded-40"])
def test_asme_welded_rows_state_the_master_curve_form(cls):
    rec = next(c for c in get_catalog().curves if c.curve_id == f"ASME-VIII:{cls}:air")
    assert "master curve" in rec.unconfirmed
    with pytest.raises(UnconfirmedSNCurveError, match="master curve"):
        rec.cycles(np.nan)

