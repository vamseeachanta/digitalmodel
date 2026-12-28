"""Unit tests for the parametric atlas engine (epic #794, pilot #796).

Covers the log-log interpolation accuracy and the two hard safety rails:
out-of-range never extrapolates, and an unknown categorical value escalates.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
import pytest

from digitalmodel.parametric.atlas import Atlas
from digitalmodel.parametric.generate import (
    RESPONSE_FUNCS,
    Axis,
    generate_atlas,
)


def _small_atlas() -> Atlas:
    return generate_atlas(
        basename="mooring_fatigue",
        physics="log_log",
        response="damage",
        axes=[
            Axis(name="tension_range_kN", scale="log",
                 grid=[150, 200, 250, 300, 350, 400]),
            Axis(name="n_cycles", scale="log", grid=[1e4, 1e5, 1e6]),
            Axis(name="area_mm2", scale="log",
                 grid=[4000, 5000, 6000, 7000, 8000]),
            Axis(name="sn_curve", values=["D", "F"]),
        ],
        response_kwargs={"environment": "seawater_cp"},
        tolerance=0.10,
    )


def test_holdout_validation_under_tolerance():
    atlas = _small_atlas()
    assert atlas.validation["passes"] is True
    assert atlas.max_rel_error <= 0.10


def test_grid_point_is_exact():
    atlas = _small_atlas()
    fn = RESPONSE_FUNCS["mooring_fatigue"]
    point = {"tension_range_kN": 250, "n_cycles": 1e5, "area_mm2": 6000, "sn_curve": "D"}
    pred = atlas.predict(point)
    assert pred.in_range
    assert pred.value == pytest.approx(fn(point, environment="seawater_cp"), rel=1e-9)


def test_n_cycles_is_exactly_linear():
    # damage is linear in n_cycles, so an off-grid n_cycles must stay near-exact
    atlas = _small_atlas()
    fn = RESPONSE_FUNCS["mooring_fatigue"]
    point = {"tension_range_kN": 250, "n_cycles": 4.2e5, "area_mm2": 6000, "sn_curve": "D"}
    pred = atlas.predict(point)
    assert pred.value == pytest.approx(fn(point, environment="seawater_cp"), rel=1e-6)


def test_out_of_range_does_not_extrapolate():
    atlas = _small_atlas()
    over = atlas.predict(
        {"tension_range_kN": 999, "n_cycles": 1e5, "area_mm2": 6000, "sn_curve": "D"}
    )
    assert over.in_range is False
    assert "outside" in over.reason

    under = atlas.predict(
        {"tension_range_kN": 250, "n_cycles": 1e5, "area_mm2": 1000, "sn_curve": "D"}
    )
    assert under.in_range is False


def test_unknown_category_escalates():
    atlas = _small_atlas()
    pred = atlas.predict(
        {"tension_range_kN": 250, "n_cycles": 1e5, "area_mm2": 6000, "sn_curve": "Z9"}
    )
    assert pred.in_range is False
    assert "sn_curve" in pred.reason


def _code_check_atlas(grid_max_tension=2000) -> Atlas:
    return generate_atlas(
        basename="code_check",
        physics="utilization_threshold",
        response="utilisation",
        axes=[
            Axis(name="outer_diameter", scale="linear", grid=[0.20, 0.28, 0.36]),
            Axis(name="wall_thickness", scale="linear", grid=[0.015, 0.025, 0.035]),
            Axis(name="effective_tension_kN", scale="linear",
                 grid=[0, grid_max_tension // 2, grid_max_tension]),
            Axis(name="bending_moment_kNm", scale="linear", grid=[0, 200, 400]),
            Axis(name="smys", values=[359e6, 448e6]),
        ],
        response_kwargs={"design_factor": 0.67, "smts_ratio": 1.185},
        tolerance=0.10,
    )


def test_code_check_atlas_accuracy():
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    atlas = _code_check_atlas()
    # on a grid knot the interpolation is exact (denser grids clear the 0.10
    # publish gate; this 3-knot test grid is deliberately coarse)
    point = {"outer_diameter": 0.28, "wall_thickness": 0.025,
             "effective_tension_kN": 1000, "bending_moment_kNm": 200, "smys": 448e6}
    pred = atlas.predict(point)
    truth = RESPONSE_FUNCS["code_check"](point, design_factor=0.67, smts_ratio=1.185)
    assert pred.value == pytest.approx(truth, rel=1e-6)


def test_code_check_straddle_escalates():
    from digitalmodel.parametric.query import _handle_utilisation

    atlas = _code_check_atlas()
    # weak section + load that drives utilisation to ~1.0: band must straddle 1.0.
    # u = 1.1052520, e = 0.1528285: truth in u / (1 +/- e) = [0.959, 1.305]
    # (#2122 r4; at 1600 kN, u = 1.1778 gives [1.022, 1.390], a decidable FAIL)
    result = _handle_utilisation(
        atlas,
        {"outer_diameter": 0.20, "wall_thickness": 0.015,
         "effective_tension_kN": 1400, "bending_moment_kNm": 80, "smys": 359e6},
    )
    assert result["in_range"] is False
    assert "straddles" in result["reason"]


def test_rao_atlas_is_linear_exact():
    import math

    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    db = "examples/workflows/rao-tabulation/input.yml"
    atlas = generate_atlas(
        basename="rao_tabulation",
        physics="linear",
        response="heave_m",
        axes=[
            Axis(name="frequency_rad_s", scale="linear",
                 grid=[0.349066, 0.448799, 0.628319, 1.047198]),
            Axis(name="heading_deg", scale="linear", grid=[0.0, 90.0]),
        ],
        response_kwargs={"database_path": db},
        tolerance=0.05,
    )
    # linear interpolation of a linear surface reproduces the workflow exactly
    assert atlas.max_rel_error == pytest.approx(0.0, abs=1e-6)
    point = {"frequency_rad_s": 2 * math.pi / 8.0, "heading_deg": 45.0}
    truth = RESPONSE_FUNCS["rao_tabulation"](point, database_path=db)
    assert atlas.predict(point).value == pytest.approx(truth, rel=1e-6)


def test_capacity_demand_handler_applies_load_case():
    from digitalmodel.parametric.generate import RESPONSE_FUNCS
    from digitalmodel.parametric.query import _handle_capacity_demand

    atlas = generate_atlas(
        basename="pile_capacity",
        physics="linear",
        response="capacity_kN",
        axes=[
            Axis(name="diameter_m", scale="linear", grid=[0.5, 1.0, 1.5, 2.0, 2.5]),
            Axis(name="embedded_length_m", scale="linear", grid=[10, 20, 30, 40, 50]),
            Axis(name="Su_kpa", scale="linear", grid=[30, 60, 90, 120, 150]),
            Axis(name="sigma_v_kpa", scale="linear", grid=[50, 150, 250, 350, 450]),
        ],
        tolerance=0.10,
    )
    assert atlas.validation["passes"]
    point = {"diameter_m": 1.0, "embedded_length_m": 30.0, "Su_kpa": 60.0,
             "sigma_v_kpa": 150.0, "demand_kN": 2000.0, "factor_of_safety": 2.0}
    result = _handle_capacity_demand(atlas, point)
    cap = RESPONSE_FUNCS["pile_capacity"](point)
    assert result["in_range"] is True
    assert result["capacity_kN"] == pytest.approx(cap, rel=1e-6)
    assert result["value"] == pytest.approx(2000.0 * 2.0 / cap, rel=1e-6)


def test_free_span_utilisation_atlas():
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    atlas = generate_atlas(
        basename="free_span",
        physics="utilization_threshold",
        response="span_utilisation",
        axes=[
            Axis(name="span_length_m", scale="linear", grid=[10, 20, 30, 40, 50, 60, 70]),
            Axis(name="od_m", scale="linear", grid=[0.20, 0.30, 0.40, 0.50, 0.60]),
            Axis(name="wt_m", scale="linear", grid=[0.012, 0.018, 0.024, 0.030]),
            Axis(name="current_velocity_ms", scale="linear", grid=[0.2, 0.5, 0.8, 1.1, 1.4]),
        ],
        tolerance=0.10,
    )
    assert atlas.validation["passes"]
    point = {"span_length_m": 30.0, "od_m": 0.30, "wt_m": 0.018, "current_velocity_ms": 0.8}
    pred = atlas.predict(point)
    truth = RESPONSE_FUNCS["free_span"](point)
    assert pred.value == pytest.approx(truth, rel=1e-6)


def test_synthetic_rope_fatigue_atlas_is_log_log_exact():
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    atlas = generate_atlas(
        basename="synthetic_rope_mooring_fatigue",
        physics="log_log",
        response="damage",
        axes=[
            Axis(name="tension_range_kN", scale="log", grid=[200, 400, 700, 1200, 2000, 3000]),
            Axis(name="n_cycles", scale="log", grid=[1e4, 1e5, 1e6, 1e7]),
            Axis(name="MBL_kN", scale="log", grid=[5000, 10000, 20000, 35000, 50000]),
        ],
        response_kwargs={"tn_intercept": 0.259, "tn_slope": 13.46,
                         "mean_load_knockdown": 0.0, "load_ratio": 0.30},
        tolerance=0.10,
    )
    # single power law -> log-log interpolation is exact
    assert atlas.max_rel_error == pytest.approx(0.0, abs=1e-9)
    point = {"tension_range_kN": 950, "n_cycles": 3.3e5, "MBL_kN": 18000}
    truth = RESPONSE_FUNCS["synthetic_rope_mooring_fatigue"](
        point, tn_intercept=0.259, tn_slope=13.46, mean_load_knockdown=0.0, load_ratio=0.30)
    assert atlas.predict(point).value == pytest.approx(truth, rel=1e-9)


def test_fatigue_bins_handler_shared_by_both_ropes(tmp_path):
    # the generalized fatigue handler must work for the MBL-slice (synthetic)
    # shape, Miner-summing per-cell damage into a life
    from digitalmodel.parametric.build import build_atlas_from_registry
    from digitalmodel.parametric.query import _handle_fatigue_bins

    atlas = build_atlas_from_registry("synthetic-rope-mooring-fatigue", atlas_root=tmp_path)
    result = _handle_fatigue_bins(atlas, {
        "MBL_kN": 18000.0, "dff": 60.0, "design_life_years": 25.0,
        "tension_range_bins": [{"tension_range_kN": 900.0, "n_cycles": 600000},
                               {"tension_range_kN": 1800.0, "n_cycles": 250000}],
    })
    assert result["in_range"] is True
    assert result["response"] == "fatigue_life_years"
    # Hand result (#2744 item 6): D = 6e5 / (0.259 x 0.05^-13.46) + 2.5e5 / (0.259 x 0.1^-13.46)
    # = 3.34759363e-8 (3.3476e-8 to five significant figures); life = 25 / D = 7.468e8 yr;
    # dff margin = life / (25 x 60) = 4.979e5.
    assert result["total_damage"] == pytest.approx(3.34759363e-8, rel=1e-8)
    assert result["value"] == pytest.approx(7.468e8, rel=1e-3)
    assert result["dff_margin"] == pytest.approx(4.979e5, rel=1e-3)
    assert result["screening_status"] == "pass"


def test_synthetic_rope_query_is_scoped_to_fatigue(tmp_path):
    # #2744 item 5: the atlas sums T-N damage only; creep and compression are not evaluated,
    # and the result must say so beside its screening_status.
    from digitalmodel.parametric.build import build_atlas_from_registry
    from digitalmodel.parametric.query import _HANDLERS

    atlas = build_atlas_from_registry("synthetic-rope-mooring-fatigue", atlas_root=tmp_path)
    result = _HANDLERS["synthetic_rope_mooring_fatigue"](atlas, {
        "MBL_kN": 18000.0, "dff": 60.0, "design_life_years": 25.0,
        "tension_range_bins": [{"tension_range_kN": 900.0, "n_cycles": 600000}],
    })
    assert result["screening_scope"] == "fatigue only"
    assert result["mechanisms_evaluated"] == ["fatigue"]
    assert result["mechanisms_not_evaluated"] == {
        "creep": "NOT_EVALUATED", "compression": "NOT_EVALUATED"}
    assert "Creep rupture and minimum tension are not evaluated" in result["disclaimer"]


def test_spectral_annual_damage_handler(tmp_path):
    from digitalmodel.parametric.build import build_atlas_from_registry
    from digitalmodel.parametric.query import _handle_annual_damage

    atlas = build_atlas_from_registry("spectral-fatigue", atlas_root=tmp_path)
    result = _handle_annual_damage(
        atlas, {"Hs": 3.5, "Tp": 11.0, "design_life_years": 25.0, "dff": 3.0})
    assert result["in_range"] is True
    assert result["response"] == "fatigue_life_years"
    assert result["value"] > 0.0
    assert result["annual_damage"] > 0.0


def test_fpso_value_atlas(tmp_path):
    from digitalmodel.parametric.build import build_atlas_from_registry
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    atlas = build_atlas_from_registry("fpso-mooring-full", atlas_root=tmp_path)
    assert atlas.validation["passes"]
    point = {"Hs": 4.0, "Tp": 11.0, "water_depth_m": 1000.0}
    pred = atlas.predict(point)
    truth = RESPONSE_FUNCS["fpso_mooring_full"](point)
    assert pred.value == pytest.approx(truth, rel=1e-6)  # on a grid knot


def test_committed_fpso_atlas_matches_current_line_model():
    """The shipped atlas is built from the current line weight and catenary solver."""
    from digitalmodel.parametric import refresh

    assert refresh.refresh_status("fpso-mooring-full")["stale"] is False
    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "fpso_mooring_full")
    point = {"Hs": 4.0, "Tp": 11.0, "water_depth_m": 1000.0}
    truth = RESPONSE_FUNCS["fpso_mooring_full"](point)
    assert atlas.predict(point).value == pytest.approx(truth, rel=1e-9)


def test_viv_safety_factor_atlas_is_log_log_exact():
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    atlas = generate_atlas(
        basename="viv_analysis",
        physics="log_log",
        response="safety_factor_inline",
        axes=[
            Axis(name="span_length_ft", scale="log", grid=[40, 60, 80, 100, 120]),
            Axis(name="current_speed_in_s", scale="log", grid=[12, 24, 36, 48, 72]),
        ],
        tolerance=0.10,
    )
    # safety factor ~ 1/(L^2 * current) -> a pure power law -> log-log exact
    assert atlas.max_rel_error == pytest.approx(0.0, abs=1e-6)
    point = {"span_length_ft": 70.0, "current_speed_in_s": 36.0}
    truth = RESPONSE_FUNCS["viv_analysis"](point)
    assert atlas.predict(point).value == pytest.approx(truth, rel=1e-6)


def test_adaptive_densifies_a_coarse_seed_to_pass():
    """The seed must straddle the S-N knee for densification to be needed.

    #2165 moved the DNV-RP-C203 seawater-CP knee from 1e7 to 1e6 cycles: for
    class D the knee stress is now 10^((11.764 - 6) / 3) = 83.43 MPa (was
    10^((11.764 - 7) / 3) = 38.73 MPa). The old tension seed [100, 250, 450] kN
    over 3000-9000 mm2 put the 250/3000 = 83.33 MPa corner just below the new
    knee, so every holdout fell on the m2 segment and the seed passed as is.
    [100, 300, 900] kN gives corner stresses 33.3 / 100 / 300 MPa at 3000 mm2,
    which straddle 83.43 MPa.
    """
    from digitalmodel.parametric.generate import generate_atlas_adaptive

    atlas = generate_atlas_adaptive(
        basename="mooring_fatigue",
        physics="log_log",
        response="damage",
        axes=[
            Axis(name="tension_range_kN", scale="log", grid=[100, 300, 900]),
            Axis(name="n_cycles", scale="log", grid=[1e4, 1e6]),
            Axis(name="area_mm2", scale="log", grid=[3000, 9000]),
            Axis(name="sn_curve", values=["D"]),
        ],
        response_kwargs={"environment": "seawater_cp"},
        tolerance=0.10,
        max_rounds=15,
    )
    assert atlas.validation["passes"]
    log = atlas.validation["densification_log"]
    assert log  # the coarse seed required densification
    # refinement targets the offending axes (the S-N knee bends tension + area),
    # never the exactly-log-linear n_cycles axis
    assert all(step["axis"] in {"tension_range_kN", "area_mm2"} for step in log)


def test_adaptive_is_a_noop_on_an_already_passing_seed():
    from digitalmodel.parametric.generate import generate_atlas_adaptive

    atlas = generate_atlas_adaptive(
        basename="rao_tabulation", physics="linear", response="heave_m",
        axes=[
            Axis(name="frequency_rad_s", scale="linear",
                 grid=[0.349066, 0.448799, 0.628319, 1.047198]),
            Axis(name="heading_deg", scale="linear", grid=[0.0, 90.0]),
        ],
        response_kwargs={"database_path": "examples/workflows/rao-tabulation/input.yml"},
        tolerance=0.05,
    )
    assert atlas.validation["passes"]
    assert atlas.validation["densification_log"] == []  # nothing to densify


def test_derived_axis_collapses_raw_inputs():
    # mooring damage depends on (tension,area) only via stress; a derived stress
    # axis lets the query pass raw tension+area and look up on stress (#830)
    from digitalmodel.parametric.generate import RESPONSE_FUNCS

    atlas = generate_atlas(
        basename="mooring_fatigue",
        physics="log_log",
        response="damage",
        axes=[
            Axis(name="stress_MPa", scale="log",
                 grid=[11, 18, 27, 40, 62, 98, 150],
                 derived={"fn": "stress_from_tension_area",
                          "inputs": ["tension_range_kN", "area_mm2"]}),
            Axis(name="n_cycles", scale="log", grid=[1e4, 1e5, 1e6]),
            Axis(name="sn_curve", values=["D", "F"]),
        ],
        response_kwargs={"environment": "seawater_cp"},
        tolerance=0.10,
    )
    # (gate density is exercised by the committed 13-knot atlas; here the point
    # is on a knot so interpolation is exact regardless)
    # query in RAW terms: stress = 320*1000/8000 = 40 MPa (a grid knot) -> exact
    raw = {"tension_range_kN": 320.0, "area_mm2": 8000.0, "n_cycles": 1e5, "sn_curve": "D"}
    truth = RESPONSE_FUNCS["mooring_fatigue"]({"stress_MPa": 40.0, "n_cycles": 1e5,
                                               "sn_curve": "D"}, environment="seawater_cp")
    assert atlas.predict(raw).value == pytest.approx(truth, rel=1e-9)
    # out-of-range reported on the DERIVED axis (tiny area -> huge stress)
    oor = atlas.predict({"tension_range_kN": 320.0, "area_mm2": 1000.0,
                         "n_cycles": 1e5, "sn_curve": "D"})
    assert oor.in_range is False and "stress_MPa" in oor.reason


def test_local_error_map_is_present_and_tighter_than_global():
    from digitalmodel.parametric import refresh

    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "code_check")
    m = atlas.validation.get("local_error_map")
    assert m, "regenerated atlas should carry a local_error_map (#828)"
    all_errs = [e for slc in m.values() for per in slc.values() for e in per]
    assert all_errs
    g = atlas.max_rel_error
    # the global figure is exactly the worst per-interval error...
    assert max(all_errs) == pytest.approx(g, rel=1e-9)
    # ...but most regions are strictly tighter than that worst case
    assert min(all_errs) < g


def test_query_band_uses_local_not_global_error():
    from digitalmodel.parametric import refresh
    from digitalmodel.parametric.query import _handle_value

    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "fpso_mooring_full")
    point = {"Hs": 3.5, "Tp": 11.0, "water_depth_m": 1000.0}
    local = atlas.local_error(point)
    assert local <= atlas.max_rel_error + 1e-12
    result = _handle_value(atlas, point)
    v, (lo, hi) = result["value"], result["confidence"]["band"]
    # band reflects the LOCAL error at this point; the error is relative to
    # the reference, so the truth lies in v / (1 +/- e) (#2122 r4)
    assert (lo, hi) == pytest.approx((v / (1 + local), v / (1 - local)), rel=1e-9)
    assert "local interp error" in result["confidence"]["basis"]


def test_save_load_roundtrip(tmp_path):
    atlas = _small_atlas()
    atlas.save(tmp_path)
    reloaded = Atlas.load(tmp_path, "mooring_fatigue")
    assert reloaded.atlas_id == atlas.atlas_id
    pd.testing.assert_frame_equal(reloaded.grid, atlas.grid)
    point = {"tension_range_kN": 275, "n_cycles": 2e5, "area_mm2": 6000, "sn_curve": "F"}
    assert reloaded.predict(point).value == pytest.approx(atlas.predict(point).value)


def test_conflicting_chain_stress():
    from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT, _handle_fatigue_bins

    atlas = Atlas.load(DEFAULT_ATLAS_ROOT, "mooring_fatigue")
    point = dict(sn_curve="DNVGL-OS-E301:studless_chain", tension_range_kN=800,
                 area_mm2=8000, n_cycles=100000, design_life_years=20, dff=3)
    # 100 MPa, Miner damage = 100000 * 100³ / 6e10.
    assert atlas.predict(point).value == pytest.approx(5 / 3)
    result = _handle_fatigue_bins(atlas, dict(point, stress_MPa=20))
    assert result["in_range"] is False


@pytest.mark.parametrize("load,area", [(-160, -8000), (160, 0), (True, 50)])
def test_invalid_chain_coordinates(load, area):
    from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT

    atlas = Atlas.load(DEFAULT_ATLAS_ROOT, "mooring_fatigue")
    assert not atlas.predict(dict(sn_curve="DNVGL-OS-E301:studless_chain",
                                  tension_range_kN=load, area_mm2=area, n_cycles=1e5)).in_range


@pytest.mark.parametrize("scf", [True, "1"])
def test_invalid_dimension_cannot_receive_fatigue_verdict(scf):
    from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT, _handle_annual_damage

    atlas = Atlas.load(DEFAULT_ATLAS_ROOT, "riser_fatigue")
    point = dict(scf=scf, viv_stress_scale=1, design_life_years=20, dff=3)
    assert not _handle_annual_damage(atlas, point)["in_range"]


def _rope(cycles, **kwargs):
    axes = [Axis("tension_range_kN", grid=[2000]), Axis("MBL_kN", grid=[5000]),
            Axis("n_cycles", grid=cycles)]
    return generate_atlas("synthetic_rope_mooring_fatigue", "linear", "damage", axes, **kwargs)


@pytest.mark.parametrize("cycles", [[1e6, 1e4], [-1, 1e5], [0, 1e5]])
def test_invalid_rope_grid(cycles):
    with pytest.raises(ValueError):
        _rope(cycles)


def test_build_id_tracks_response_inputs(tmp_path):
    template = tmp_path / "case.yml"
    template.write_text("case: 1")
    a = _rope([1e4, 1e6], input_template=template)
    b = _rope([1e4, 1e6], input_template=template, response_kwargs={"tn_intercept": .1295})
    assert b.grid.damage.iloc[-1] == pytest.approx(2 * 1e6 * .4**13.46 / .259)
    template.write_text("case: 2")
    c = _rope([1e4, 1e6], input_template=template)
    assert len({a.atlas_id, b.atlas_id, c.atlas_id}) == 3


def test_unbounded_life_is_not_a_numeric_knot():
    axes = [Axis("current_wall_thickness_mm", grid=[10]),
            Axis("corrosion_rate_mm_yr", grid=[0, .1])]
    with pytest.raises(ValueError, match="corrosion_rate"):
        generate_atlas("inspection_planning", "linear", "life", axes)


def test_weather_centres_detect_and_refine():
    from math import exp
    from digitalmodel.parametric.generate import generate_atlas_adaptive

    args = ("weather_window", "linear", "operability_pct",
            [Axis("hs_limit_m", grid=[2, 2.5, 3, 3.5, 4]),
             Axis("required_window_hours", grid=[12, 24, 36, 48, 72])])
    point = dict(hs_limit_m=2.25, required_window_hours=60)
    direct = 100 * 3222 / 8760 * exp(-60 / 34.3)
    coarse = generate_atlas(*args)
    assert not coarse.validation["passes"]
    assert coarse.local_error(point) >= .1318
    fine = generate_atlas_adaptive(*args)
    assert fine.validation["passes"]
    assert fine.predict(point).value == pytest.approx(direct, rel=.01)


@pytest.mark.parametrize("durations", [[12, 24, 36, 48, 60, 72], [72]])
def test_weather_validation_detects_errors_at_duration_bounds(durations):
    axes = [Axis("hs_limit_m", grid=[2, 2.25, 2.5, 3, 3.5, 4]),
            Axis("required_window_hours", grid=durations)]
    old = generate_atlas("weather_window", "linear", "operability_pct", axes)
    assert not old.validation["passes"]
    for hs in (2.15, 2.73):
        point = dict(hs_limit_m=hs, required_window_hours=72)
        direct = RESPONSE_FUNCS["weather_window"](point)
        error = old.predict(point).value / direct - 1
        assert old.local_error(point) >= error > .10
    samples = old.validation["worst_samples"]
    assert any(sample["point"]["required_window_hours"] == 72 for sample in samples)
    assert len({tuple(sample["point"].values()) for sample in samples}) == len(samples)
    if len(durations) > 1:
        assert any(60 < s["point"]["required_window_hours"] < 72
                   and s["rel_error"] > .10 for s in samples)


def test_weather_published_band_includes_persistence_at_long_windows():
    from math import exp
    from digitalmodel.parametric.query import DEFAULT_ATLAS_ROOT, _handle_value

    atlas = Atlas.load(DEFAULT_ATLAS_ROOT, "weather_window")
    assert atlas.validation["passes"] and atlas.max_rel_error <= .10
    # Count 3 h samples and runs independently of analyse_persistence.
    # The mean window is rounded to 0.1 h before the exponential model.
    for hs, hours, runs in [(2.15, 2940, 91), (2.73, 4884, 106)]:
        for duration in (72, 12, 60, 68):
            point = dict(hs_limit_m=hs, required_window_hours=np.int32(duration))
            expected = 100 * hours / 8760 * exp(-duration / round(hours / runs, 1))
            result = _handle_value(atlas, point)
            assert result["value"] == pytest.approx(expected, rel=.10)
            low, high = result["confidence"]["band"]
            assert low <= expected <= high


def test_weather_inputs_are_positive_real_scalars():
    response = RESPONSE_FUNCS["weather_window"]
    point = dict(hs_limit_m=np.int32(2), required_window_hours=np.int32(72))
    assert response(point) > 0
    for name in point:
        for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                    np.datetime64("2000-01-01"), 1+0j, "wrong", 0, -1):
            with pytest.raises((TypeError, ValueError)):
                response({**point, name: bad})


def test_weather_validation_controls():
    from digitalmodel.parametric.generate import generate_atlas_adaptive

    args = ("weather_window", "linear", "operability_pct",
            [Axis("hs_limit_m", grid=[2]), Axis("required_window_hours", grid=[12, 24])])
    assert generate_atlas_adaptive(*args, max_rounds=np.int32(0)).validation["passes"]
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                np.datetime64("2000-01-01"), 1+0j, "wrong", -1):
        with pytest.raises((TypeError, ValueError)):
            generate_atlas_adaptive(*args, max_rounds=bad)
        with pytest.raises((TypeError, ValueError)):
            generate_atlas(*args, tolerance=bad)
    with pytest.raises(ValueError):
        generate_atlas_adaptive(*args, max_rounds=1.5)


@pytest.mark.parametrize("adaptive", [False, True])
@pytest.mark.parametrize("hours", [72, np.int32(72)])
def test_single_point_weather_grid_has_no_validation_evidence(adaptive, hours):
    from digitalmodel.parametric.generate import generate_atlas_adaptive

    build = generate_atlas_adaptive if adaptive else generate_atlas
    axes = [Axis("hs_limit_m", grid=[2.15]), Axis("required_window_hours", grid=[hours])]
    result = build("weather_window", "linear", "operability_pct", axes)
    assert len(result.grid) == 1
    assert result.validation["passes"] is False
    assert result.validation["n_holdout"] == 0
    assert result.validation["worst_samples"] == []
    assert "refinement_point" not in result.validation
    if adaptive:
        assert result.validation["densification_log"] == []


def test_weather_grid_requires_both_numeric_axes():
    for name in ("hs_limit_m", "required_window_hours"):
        with pytest.raises(ValueError, match="axes"):
            generate_atlas("weather_window", "linear", "operability_pct", [Axis(name, grid=[2])])
        for bad in (True, np.bool_(True), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
                    np.datetime64("2000-01-01"), 1+0j, "wrong", 0, -1):
            axes = [Axis("hs_limit_m", grid=[2]), Axis("required_window_hours", grid=[72])]
            next(ax for ax in axes if ax.name == name).grid[0] = bad
            with pytest.raises((TypeError, ValueError)):
                generate_atlas("weather_window", "linear", "operability_pct", axes)


def test_weather_edition_matches_dnv_archive():
    from digitalmodel.parametric import refresh

    # DNV service documents archive, identifier DNV-RP-H103:201402.
    standard = {"id": "DNV-RP-H103", "edition": "2014-02"}
    assert standard in refresh.STANDARDS["weather_window"]
    atlas = Atlas.load(refresh.DEFAULT_ATLAS_ROOT, "weather_window")
    assert atlas.provenance["standards"] == refresh.STANDARDS["weather_window"]
    assert atlas.atlas_id == refresh.content_fingerprint("weather-window")[:12]
