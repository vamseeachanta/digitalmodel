"""Zero GM and zero effective MCT after hydrostatic-table interpolation (#7774 follow-up).

Assumed inputs, no published case. Exact decimal arithmetic, worked here by hand:
added mass w = 0.05 x 80 m3 x 1.025 t/m3 = 4.1 t, final displacement 1029.1 t, so the
interpolation fraction is 4.1 / 10.25 = 0.4 between the rows at 1025 t and 1035.25 t.

* KM = 6.4 + 0.4 (5.65 - 6.4) = 6.1 m; KG = (1025 x 6 + 4.1 x 6) / 1029.1 = 6 m;
  free-surface correction 1.025 x 100.4 / 1029.1 = 102.91 / 1029.1 = 0.1 m;
  GM = 6.1 - 6 - 0.1 = 0 m.
* MCT = 86 + 0.4 (76 - 86) = 82 t m/m; reduction 1.025 x 1600 / 20 = 82 t m/m;
  effective MCT = 0.

Both are exactly zero, so list and trim are not established. The row
(1029.1, 5.02, 6.1, 82) lies on both chords; inserting it must not change the outcome.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.process_piping.floater_screen import ballast_list_trim, ballast_time

HYDRO = dict(displacement_t=1025, kg_m=6, tcg_m=0, km_t_m=6.4, lcf_m=10,
             mct_t_m_per_m=86, tonnes_per_m_immersion=205, lbp_m=20)
TANK = dict(capacity_m3=80, density_t_m3=1.025, x_m=11, y_m=1, z_m=6,
            free_surface_inertia_m4=100.4, free_surface_inertia_long_m4=1600)
ENDS = [(1025, 5, 6.4, 86), (1035.25, 5.05, 5.65, 76)]
MIDDLE = (1029.1, 5.02, 6.1, 82)


def _table(rows):
    return [dict(displacement_t=d, draft_m=t, km_t_m=k, lcf_m=10, mct_t_m_per_m=m)
            for d, t, k, m in rows]


def _args(rows=ENDS, tank=TANK):
    return dict(hydrostatics=HYDRO, tanks=[tank], fill_fractions=[0.05],
                hydrostatic_table=_table(rows))


def _assert_not_established(step):
    assert step["gm_t_m"] == 0.0
    assert step["mct_effective_t_m_per_m"] == 0.0
    assert step["list_status"] == "not established"
    assert step["trim_status"] == "not established"
    for key in ("list_deg", "trim_change_m", "draft_change_aft_m", "draft_change_fwd_m"):
        assert step[key] is None


@pytest.mark.parametrize("rows", [ENDS, [ENDS[0], MIDDLE, ENDS[1]]],
                         ids=["two rows", "with intermediate row"])
def test_interpolated_zero_gm_and_mct_are_not_established(rows):
    step = ballast_list_trim(**_args(rows))["steps"][0]
    assert step["added_mass_t"] == pytest.approx(4.1, rel=1e-15)
    assert step["km_t_m"] == pytest.approx(6.1, rel=1e-14)
    _assert_not_established(step)


def test_ballast_time_passes_the_same_zero_through():
    r = ballast_time(volume_m3=80, pump_flow_m3_h=40, list_trim=_args())
    _assert_not_established(r["list_and_trim"]["steps"][0])


def test_inserting_the_exact_row_does_not_change_statuses():
    two = ballast_list_trim(**_args())["steps"][0]
    three = ballast_list_trim(**_args([ENDS[0], MIDDLE, ENDS[1]]))["steps"][0]
    for key in ("list_status", "trim_status", "list_deg", "trim_change_m"):
        assert two[key] == three[key]


def test_small_positive_margins_are_still_estimates():
    # i_T 100.39: GM = 1.025 x 0.01 / 1029.1 = 9.9602e-6 m; i_L 1599.9:
    # MCT = 82 - 1.025 x 1599.9 / 20 = 0.005125 t m/m. Both far above roundoff.
    tank = dict(TANK, free_surface_inertia_m4=100.39, free_surface_inertia_long_m4=1599.9)
    step = ballast_list_trim(**_args(tank=tank))["steps"][0]
    assert step["gm_t_m"] == pytest.approx(0.010250 / 1029.1, rel=1e-6)
    assert step["mct_effective_t_m_per_m"] == pytest.approx(0.005125, rel=1e-6)
    assert step["list_status"] == step["trim_status"] == "estimate"
    # trim = -w (x - LCF) / MCT = -4.1 x 1 / 0.005125 = -800 m
    assert step["trim_change_m"] == pytest.approx(-800, rel=1e-6)


def test_numpy_integer_table_entries_match_python_numbers():
    rows = _table(ENDS)
    rows[0] = {k: v if k == "km_t_m" else np.int64(v) for k, v in rows[0].items()}
    rows[1]["mct_t_m_per_m"] = np.int32(76)
    step = ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[0.05],
                             hydrostatic_table=rows)["steps"][0]
    _assert_not_established(step)


@pytest.mark.parametrize("bad", [
    float("nan"), float("inf"), None, True, np.bool_(True), np.timedelta64(1, "s"),
    datetime.timedelta(seconds=1), datetime.datetime(2026, 1, 1), 1 + 0j, "6.4", "abc",
    np.ma.masked,
], ids=repr)
def test_table_refuses_non_real_entries(bad):
    rows = _table(ENDS)
    rows[1]["km_t_m"] = bad
    with pytest.raises(ValueError, match=r"hydrostatic_table\[1\].km_t_m"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[0.05],
                          hydrostatic_table=rows)


def test_table_refuses_a_fully_missing_column():
    rows = [{k: v for k, v in r.items() if k != "mct_t_m_per_m"} for r in _table(ENDS)]
    with pytest.raises(ValueError, match=r"hydrostatic_table\[0\] missing mct_t_m_per_m"):
        ballast_list_trim(hydrostatics=HYDRO, tanks=[TANK], fill_fractions=[0.05],
                          hydrostatic_table=rows)
