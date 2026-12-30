"""After-merge read of #7417: expand_cases gives every case a distinct case_id.

Inputs are the #7297 test values: F_H = 500 N/m, F_L = 200 N/m, mu = 0.6,
Table 3-6. Hand values (no code): for the 323.9 x 12.7 mm pipe with 40 mm
coating at 7850/3040/0/1025 kg/m3, W_s = 1031.572 N/m; the required lateral
weight is 1.41 x (500 + 0.6 x 200) / 0.6 = 874.2 / 0.6 = 1457.0 N/m, so it is
not stable. The 508.0 x 19.1 mm pipe gives W_s = 1582.345 N/m, stable.
"""

import datetime

import numpy as np
import pytest

from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    evaluate_case,
    expand_cases,
)

DENSITIES = {"steel_density_kgm3": 7850.0, "coating_density_kgm3": 3040.0,
             "content_density_kgm3": 0.0, "water_density_kgm3": 1025.0}
L1 = {"name": "l1", "peak_horizontal_n_per_m": 500.0, "peak_lift_n_per_m": 200.0}
P324 = {"name": "p324", "od_m": 0.3239, "wt_m": 0.0127}
P508 = {"name": "p508", "od_m": 0.508, "wt_m": 0.0191}


def _kwargs(**changes):
    kwargs = dict(pipes=[P324], coating_thicknesses_m=[0.04], soils=["sand_rock"],
                  peak_load_sets=[L1], friction_coefficients={"sand_rock": 0.6, "clay": 0.4},
                  table="3-6", **DENSITIES)
    kwargs.update(changes)
    return kwargs


def test_the_reviewed_matrix_has_its_hand_values():
    cases = expand_cases(**_kwargs(pipes=[P324, P508]))
    results = [evaluate_case(case) for case in cases]
    assert [r["case_id"] for r in results] == ["p324-c0.04-sand_rock-l1", "p508-c0.04-sand_rock-l1"]
    assert [round(r["submerged_weight_n_per_m"], 3) for r in results] == [1031.572, 1582.345]
    assert results[0]["required_weight_n_per_m"] == pytest.approx(1457.0)
    assert [r["is_stable"] for r in results] == [False, True]


def test_two_pipes_with_one_name_are_refused():
    # The review repro: same name, opposite verdicts.
    with pytest.raises(ValueError, match="pipe name repeated: p324"):
        expand_cases(**_kwargs(pipes=[P324, dict(P508, name="p324")]))


def test_a_repeated_soil_is_refused():
    with pytest.raises(ValueError, match="soil repeated: sand_rock"):
        expand_cases(**_kwargs(soils=["sand_rock", "sand_rock"]))


def test_a_repeated_load_set_name_is_refused():
    with pytest.raises(ValueError, match="load set name repeated: l1"):
        expand_cases(**_kwargs(peak_load_sets=[L1, dict(L1, peak_horizontal_n_per_m=900.0)]))


@pytest.mark.parametrize("coatings", [[0.04, 0.04000001], [0.04, 0.04]])
def test_coatings_that_print_alike_are_refused(coatings):
    with pytest.raises(ValueError, match="case_id repeated: p324-c0.04-sand_rock-l1"):
        expand_cases(**_kwargs(coating_thicknesses_m=coatings))


def test_a_hyphen_in_a_name_cannot_rebuild_another_id():
    pipes = [{"name": "a", "od_m": 0.3239, "wt_m": 0.0127},
             {"name": "a-c0.04-clay-l1", "od_m": 0.508, "wt_m": 0.0191}]
    loads = [dict(L1, name="l1"), dict(L1, name="l1-c0.04-clay-l1")]
    with pytest.raises(ValueError, match="case_id repeated: a-c0.04-clay-l1-c0.04-clay-l1"):
        expand_cases(**_kwargs(pipes=pipes, peak_load_sets=loads, soils=["clay"]))


def test_repeated_hydrodynamic_set_ids_are_refused():
    gap = {"value": "not established", "reason": "named gap"}
    hset = {"set_id": "s1", "water_depth_m": 100.0, "near_bed_current_m_s": gap,
            "seabed_wave_velocity_m_s": gap}
    with pytest.raises(ValueError, match="case_id repeated"):
        expand_cases(**_kwargs(hydrodynamic_sets=[hset, dict(hset, water_depth_m=200.0)]))


@pytest.mark.parametrize("name", [None, 3, "", "  ", b"p324"])
def test_a_pipe_or_load_name_that_is_not_text_is_refused(name):
    with pytest.raises(TypeError, match="non-blank text"):
        expand_cases(**_kwargs(pipes=[dict(P324, name=name)]))
    with pytest.raises(TypeError, match="non-blank text"):
        expand_cases(**_kwargs(peak_load_sets=[dict(L1, name=name)]))


def test_numpy_integers_are_accepted_as_numbers():
    ints = {key: np.int64(value) for key, value in DENSITIES.items()}
    case = expand_cases(**_kwargs(coating_thicknesses_m=[np.int64(0)],
                                  peak_load_sets=[dict(L1, peak_lift_n_per_m=np.int32(200))],
                                  **ints))[0]
    # Bare 323.9 x 12.7 mm pipe: 127.640 N/m, as in the #7417 review.
    assert round(evaluate_case(case)["submerged_weight_n_per_m"], 3) == 127.640


BAD = [True, np.bool_(False), None, np.timedelta64(1), np.datetime64("2026-12-26"),
       datetime.timedelta(seconds=1), datetime.datetime(2026, 12, 26), 1 + 0j,
       np.complex128(1), "0.04", np.ma.masked]


def _place(where, bad):
    if where == "coating":
        return {"coating_thicknesses_m": [bad]}
    if where == "od":
        return {"pipes": [dict(P324, od_m=bad)]}
    if where == "wt":
        return {"pipes": [dict(P324, wt_m=bad)]}
    if where == "load":
        return {"peak_load_sets": [dict(L1, peak_horizontal_n_per_m=bad)]}
    if where == "friction":
        return {"friction_coefficients": {"sand_rock": bad}}
    if where == "depth":
        return {"water_depth_m": bad}
    return {where: bad}


WHERE = ["coating", "od", "wt", "load", "friction", "depth", *DENSITIES]


@pytest.mark.parametrize("where", WHERE)
@pytest.mark.parametrize("bad", BAD, ids=repr)
def test_non_real_values_are_refused_everywhere(where, bad):
    if where == "depth" and bad is None:
        pytest.skip("water_depth_m=None means no depth given (the default)")
    with pytest.raises(TypeError, match="real"):
        expand_cases(**_kwargs(**_place(where, bad)))


@pytest.mark.parametrize("where", WHERE)
@pytest.mark.parametrize("bad", [float("nan"), np.float64("inf"), -1.0])
def test_nan_infinity_and_negatives_are_refused_everywhere(where, bad):
    with pytest.raises(ValueError, match="finite"):
        expand_cases(**_kwargs(**_place(where, bad)))


@pytest.mark.parametrize("coatings", ["0.04", np.ma.array([0.04, 0.08], mask=[False, True])])
def test_text_or_a_masked_coating_list_is_refused(coatings):
    with pytest.raises(TypeError):
        expand_cases(**_kwargs(coating_thicknesses_m=coatings))


def test_a_fully_missing_column_is_named():
    with pytest.raises(ValueError, match="needs 'od_m'"):
        expand_cases(**_kwargs(pipes=[{"name": "p", "wt_m": 0.01}]))
    with pytest.raises(ValueError, match="needs 'name'"):
        expand_cases(**_kwargs(peak_load_sets=[{"peak_horizontal_n_per_m": 1.0,
                                                "peak_lift_n_per_m": 1.0}]))


def test_density_required_for_any_coated_pipe():
    bare = expand_cases(**_kwargs(coating_thicknesses_m=[0], coating_density_kgm3=0))[0]
    assert evaluate_case(bare)["submerged_weight_n_per_m"] == pytest.approx(127.640, abs=0.001)
    with pytest.raises(ValueError, match="coating_density_kgm3"):
        expand_cases(**_kwargs(coating_thicknesses_m=[0, 0.04], coating_density_kgm3=0))


def test_peak_load_symbols_match_the_catalogue():
    case = expand_cases(**_kwargs())[0]
    assert "locator assumed" in case["method"]
    basis = case["load_case"]["load_basis"]
    assert "C_Y* (Table 3-9)" in basis and "C_Z* (Table 3-10)" in basis
