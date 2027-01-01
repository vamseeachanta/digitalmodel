"""Tests for the deepwater dual-gradient drilling-window screen (issue #1037).

Closed-form / license-free. Physical-relationship checks (DGD pressure profile,
wider window, fewer casing strings, riser margin) plus a direct ``router(cfg)``
test that does NOT go through engine.py.
"""

import json
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.well.drilling.dual_gradient import (
    SEAWATER_EMW_PPG,
    DrillingWindow,
    DualGradientScreen,
    router,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
INPUT_YML = REPO_ROOT / "examples" / "workflows" / "dual-gradient" / "input.yml"

# Realistic 2000 m water-depth narrow window (TVD from rig floor, EMW ppg).
_AIR_GAP = 75.0
_WATER_DEPTH = 6561.7
_DML = _AIR_GAP + _WATER_DEPTH  # mud line depth, ft


def _window():
    return DrillingWindow(
        depths_ft=[_DML + 50, _DML + 2000, _DML + 5000, _DML + 8000, _DML + 11000],
        pore_emw_ppg=[8.6, 9.2, 10.6, 12.4, 13.8],
        fracture_emw_ppg=[9.6, 11.4, 12.9, 14.4, 15.6],
    )


def _screen(**overrides):
    base = dict(
        water_depth_ft=_WATER_DEPTH,
        window=_window(),
        air_gap_ft=_AIR_GAP,
        seawater_emw_ppg=SEAWATER_EMW_PPG,
        kick_margin_ppg=0.3,
        fracture_margin_ppg=0.3,
    )
    base.update(overrides)
    return DualGradientScreen(**base)


# -- pressure / EMW profile -------------------------------------------------


def test_dual_gradient_emw_below_conventional_for_same_mud():
    """Below the mud line the seawater column pulls the DGD EMW below the
    constant single-gradient EMW for the same deep mud weight."""
    s = _screen()
    mw = 12.0
    d = _DML + 5000
    assert s.emw_dual_gradient(d, mw) < s.emw_conventional(d, mw)
    assert s.emw_conventional(d, mw) == pytest.approx(mw)


def test_dual_gradient_above_mud_line_is_seawater_from_sea_level():
    """Above the mud line the column is air over the air gap, then seawater.

    D = Dml - 500 ft: seawater height = D - air gap = WD - 500 ft, so
    EMW = 8.55 * (6561.7 - 500) / (6636.7 - 500) (issue #6345).
    """
    s = _screen()
    d = _DML - 500
    expected = SEAWATER_EMW_PPG * (_WATER_DEPTH - 500) / d
    assert s.emw_dual_gradient(d, 14.0) == pytest.approx(expected, rel=1e-12)
    assert s.bhp_dual_gradient(_AIR_GAP, 14.0) == 0.0


def test_dual_gradient_bhp_matches_two_column_hydrostatic():
    s = _screen()
    mw = 13.0
    d = _DML + 6000
    expected = 0.052 * (SEAWATER_EMW_PPG * _WATER_DEPTH + mw * (d - _DML))
    assert s.bhp_dual_gradient(d, mw) == pytest.approx(expected)
    # and the DGD BHP is below the single-gradient BHP for the same mud
    assert s.bhp_dual_gradient(d, mw) < s.bhp_conventional(d, mw)


def test_dgd_emw_approaches_mud_weight_at_great_depth():
    s = _screen()
    mw = 13.0
    shallow = s.emw_dual_gradient(_DML + 500, mw)
    deep = s.emw_dual_gradient(_DML + 30000, mw)
    assert shallow < deep < mw  # converges toward MW but never reaches it


# -- window widening --------------------------------------------------------


def test_window_scaling_factor():
    """DGD admissible mud-weight band == conventional band * D / (D - Dml)."""
    s = _screen()
    for d in (_DML + 250, _DML + 3000, _DML + 9000):
        conv = s.available_window_ppg("conventional", d)
        dgd = s.available_window_ppg("dual_gradient", d)
        assert dgd == pytest.approx(conv * d / (d - _DML))
        assert dgd > conv  # strictly wider below the mud line


@pytest.mark.parametrize("step", [250.0, 10.0])
def test_seawater_above_fracture_ceiling_has_no_finite_minimum(step, tmp_path):
    # Field-unit head balance, 0.052 psi/ft/ppg. At 5010 ft the ceiling
    # is 2217.129408 psi, below the 2223 psi water head even with no mud.
    profile = dict(depths_ft=[5000, 10000], pore_emw_ppg=[8.1, 11],
                   fracture_emw_ppg=[8.8, 14])
    geometry = dict(water_depth_ft=5000, air_gap_ft=0)
    screen = DualGradientScreen(**geometry, window=DrillingWindow(**profile))
    mode = "dual_gradient"
    assert screen.available_window_ppg(mode, 5000) == float("-inf")
    assert screen.available_window_ppg(mode, 5010) == pytest.approx(-11.2896)
    assert screen.min_available_window_ppg(mode, step) == float("-inf")
    cfg = {"_config_dir_path": str(tmp_path), mode: {
        "geometry": geometry, "window": profile, "step_ft": step,
    }}
    result = router(cfg)[mode]
    saved = json.loads(Path(result["summary_json"]).read_text(encoding="utf-8"))["result"]
    assert saved["min_window_ppg"][mode] is None
    assert saved["casing_design"][mode]["window_violated"]
    assert saved["casing_design"][mode]["n_strings"] == 0
    assert saved["casing_design"]["strings_saved_by_dgd"] is None


def test_clamped_fracture_ceiling_applies_up_to_mud_line(tmp_path):
    # The first fracture value holds above 5150 ft. At x ft below the mud
    # line the upper bound is 8.54 + (8.54 - 8.55)*5000/x = 8.54 - 50/x.
    mode = "dual_gradient"
    geometry = dict(water_depth_ft=np.int32(5000), air_gap_ft=0)
    profile = dict(depths_ft=[5150, 5250], pore_emw_ppg=[7.7, 7.7],
                   fracture_emw_ppg=[8.84, 9.04])
    screen = DualGradientScreen(**geometry, window=DrillingWindow(**profile))
    assert screen.mud_weight_bounds(mode, 5050)[1] == pytest.approx(7.54)
    assert screen.mud_weight_bounds(mode, 5010)[1] == pytest.approx(3.54)
    step = np.int32(100)
    out = router({"_config_dir_path": str(tmp_path), mode: {
        "geometry": geometry, "window": profile, "step_ft": step,
    }})[mode]
    saved = json.loads(Path(out["summary_json"]).read_text(encoding="utf-8"))["result"]
    design = saved["casing_design"][mode]
    assert design["window_violated"]
    assert design["n_strings"] == 0
    assert design["seat_depths_ft"] == design["section_mud_weights_ppg"] == []
    assert saved["casing_design"]["strings_saved_by_dgd"] is None
    assert saved["min_window_ppg"][mode] is None
    assert screen.min_available_window_ppg(mode, step) == float("-inf")
    assert screen.available_window_ppg(mode, 5000) == float("-inf")


def test_pore_head_above_seawater_rejects_first_section(tmp_path):
    # Second reader's profile. SLB hydrostatic pressure, drilling definition:
    # at 5025 ft the adjusted EMW is 8.55 - 0.75 * 25/250 + 0.3 = 8.775.
    # This requires (8.775 * 5025 - 42750) / 25 ppg. Closer to the mud
    # line the required weight grows without bound.
    mode = "dual_gradient"
    geometry = dict(water_depth_ft=np.int32(5000), air_gap_ft=0)
    profile = dict(depths_ft=[5000, 5250], pore_emw_ppg=[8.55, 7.8],
                   fracture_emw_ppg=[9.2, 9.2])
    screen = DualGradientScreen(**geometry, window=DrillingWindow(**profile))
    assert screen.mud_weight_bounds(mode, 5025)[0] == pytest.approx(53.775)
    assert screen.bhp_dual_gradient(5025, 15.9) == pytest.approx(2243.67)
    assert screen.bhp_dual_gradient(5025, 53.775) == pytest.approx(2292.9075)
    out = router({"_config_dir_path": str(tmp_path), mode: {
        "geometry": geometry, "window": profile, "step_ft": np.int32(250),
    }})[mode]
    saved = json.loads(Path(out["summary_json"]).read_text(encoding="utf-8"))["result"]
    design = saved["casing_design"][mode]
    assert design["window_violated"]
    assert design["n_strings"] == 0
    assert design["seat_depths_ft"] == design["section_mud_weights_ppg"] == []
    assert saved["casing_design"]["strings_saved_by_dgd"] is None
    assert saved["min_window_ppg"][mode] is None
    assert screen.available_window_ppg(mode, 5000) == float("-inf")


def test_equal_pore_head_sets_right_hand_floor_with_air_gap():
    # Water and pore heads both equal 40000 ft·ppg. Below the mud line,
    # ((8 - 0.001*x)*(5000 + x) - 40000)/x = 3 - 0.001*x.
    # The 2.5 ppg floor at TD alone would underbalance the whole interval.
    screen = _screen(
        water_depth_ft=4000, air_gap_ft=1000, seawater_emw_ppg=10,
        window=DrillingWindow(depths_ft=[5000, 5500], pore_emw_ppg=[7.7, 7.2],
                              fracture_emw_ppg=[9, 9]),
    )
    design = screen.casing_design("dual_gradient", np.int32(500))
    assert design.section_mud_weights_ppg == pytest.approx([3.0])
    assert not design.window_violated
    _assert_sections_inside_window(screen, design)


def test_no_savings_when_seawater_exceeds_ceiling_below_mud_line(tmp_path):
    # At 5050 ft the head allowance is 0.052 * (8.45*5050 - 8.55*5000)
    # = -4.03 psi. Even the upper bound is -4.03/(0.052*50) = -1.55 ppg.
    mode = "dual_gradient"
    cfg = {"_config_dir_path": str(tmp_path), mode: {
        "geometry": {"water_depth_ft": 5000, "air_gap_ft": 0},
        "window": {
            "depths_ft": [5000, 5050, 10000],
            "pore_emw_ppg": [8.1, 8.1, 11],
            "fracture_emw_ppg": [8.9, 8.75, 14],
        },
        "step_ft": 50,
    }}
    out = router(cfg)[mode]
    saved = json.loads(Path(out["summary_json"]).read_text(encoding="utf-8"))
    assert saved["result"] == out["result"]
    assert saved["result"]["min_window_ppg"][mode] == pytest.approx(-1.55)
    designs = saved["result"]["casing_design"]
    assert not designs["conventional"]["window_violated"]
    assert designs[mode]["window_violated"]
    assert designs[mode]["n_strings"] == 0
    assert designs[mode]["seat_depths_ft"] == []
    assert designs[mode]["section_mud_weights_ppg"] == []
    assert designs["strings_saved_by_dgd"] is None


@pytest.mark.parametrize("fracture, upper", [(7.425, 0), (7.925, 3)])
def test_section_requires_strictly_positive_mud(fracture, upper):
    # At TD, (fracture - 0.3)*6 - 8.55*5 gives 0 or 3 ppg.
    screen = _screen(
        water_depth_ft=np.int32(5000), air_gap_ft=0,
        window=DrillingWindow(depths_ft=[5000, 6000], pore_emw_ppg=[6, 6],
                              fracture_emw_ppg=[9, fracture]),
    )
    design = screen.casing_design("dual_gradient", step_ft=np.int32(1000))
    if upper == 0:
        assert design.window_violated
        assert design.section_mud_weights_ppg == []
    else:
        assert not design.window_violated
        weight, = design.section_mud_weights_ppg
        assert 0 < weight <= upper


@pytest.mark.parametrize("step", [np.int32(500), 100])
def test_interior_fracture_minimum_limits_positive_weight(step, tmp_path):
    # Synthetic profile from the second reader. Applying SLB's field-unit
    # hydrostatic equation separately to the water and mud columns
    # gives U(x) = 13.555 + 0.001*x + 25/x, x in ft below the mud line.
    # The last two terms are equal at the minimum, x = sqrt(25/0.001).
    mode = "dual_gradient"
    cfg = {"_config_dir_path": str(tmp_path), mode: {
        "geometry": {"water_depth_ft": 5000, "air_gap_ft": 0},
        "window": {"depths_ft": [5000, 5500], "pore_emw_ppg": [7.4, 7.4],
                   "fracture_emw_ppg": [8.855, 9.355]},
        "step_ft": step,
    }}
    out = router(cfg)[mode]
    result = json.loads(Path(out["summary_json"]).read_text(encoding="utf-8"))["result"]
    assert result == out["result"]
    design = result["casing_design"][mode]
    assert not design["window_violated"]
    assert design["n_strings"] == 1
    assert design["seat_depths_ft"] == [5500]
    weight, = design["section_mud_weights_ppg"]
    # At 5150 ft, fracture EMW is 8.855 + 150 * 0.001 before the margin.
    assert 0.052 * (8.55 * 5000 + weight * 150) <= 0.052 * 8.705 * 5150
    expected = 13.555 + 2 * (0.001 * 25) ** 0.5
    assert weight == pytest.approx(expected, rel=1e-12)
    assert result["min_window_ppg"][mode] == pytest.approx(expected, rel=1e-12)


def test_equal_head_caps_weight_at_the_mud_line_limit():
    # Equal head at the mud line cancels the 1/x term. The ceiling
    # 8 + 5000*0.001 + 0.001*x tends to 13 ppg from above.
    screen = _screen(
        water_depth_ft=4000, air_gap_ft=1000, seawater_emw_ppg=10,
        window=DrillingWindow(depths_ft=[5000, 5500], pore_emw_ppg=[6, 6],
                              fracture_emw_ppg=[8.3, 8.8]),
    )
    design = screen.casing_design("dual_gradient", 500)
    assert design.seat_depths_ft == [5500]
    assert design.section_mud_weights_ppg == pytest.approx([13])
    assert screen.min_available_window_ppg("dual_gradient", 500) == pytest.approx(13)


def test_interior_pore_maximum_with_air_gap():
    # 4000 ft of water at 10 ppg. The adjusted floor from 5100 to 5500 ft
    # is 7.995 - 0.001*x, giving L(x) = 2.995 - 0.001*x - 25/x.
    screen = _screen(
        water_depth_ft=4000, air_gap_ft=1000, seawater_emw_ppg=10,
        window=DrillingWindow(depths_ft=[5000, 5100, 5500],
                              pore_emw_ppg=[7, 7.595, 7.195],
                              fracture_emw_ppg=[10, 10, 10]),
    )
    design = screen.casing_design("dual_gradient", 500)
    assert design.section_mud_weights_ppg == pytest.approx(
        [2.995 - 2 * (0.001 * 25) ** 0.5], rel=1e-12,
    )


def test_interior_width_minimum_with_positive_lower_bound():
    # The margin-adjusted EMW gap is 0.005 + 0.001*x. Multiplying by
    # (5000+x)/x gives 5.005 + 0.001*x + 25/x. Neither bound turns here.
    screen = _screen(
        water_depth_ft=5000, air_gap_ft=0,
        window=DrillingWindow(depths_ft=[5100, 5500], pore_emw_ppg=[8.2, 8.2],
                              fracture_emw_ppg=[8.905, 9.305]),
    )
    assert screen.min_available_window_ppg("dual_gradient", 500) == pytest.approx(
        5.005 + 2 * (0.001 * 25) ** 0.5, rel=1e-12,
    )


def test_router_validates_numeric_inputs_before_conversion(tmp_path):
    cfg = {"_config_dir_path": str(tmp_path), "dual_gradient": {
        "geometry": {"water_depth_ft": 5000, "air_gap_ft": 0},
        "window": {"depths_ft": [5000, 5050], "pore_emw_ppg": [8, 8],
                   "fracture_emw_ppg": [9, 10]},
        "step_ft": 50,
    }}
    settings = cfg["dual_gradient"]
    for bad in (True, np.bool_(True), np.ma.masked, np.nan, None,
                np.timedelta64(1, "D"), np.datetime64("2026-01-01"),
                np.complex128(1), "bad"):
        settings["step_ft"] = bad
        with pytest.raises((TypeError, ValueError), match="step_ft"):
            router(cfg)
    settings["step_ft"] = np.int32(50)
    for column in ([None, None], [True, 10], np.ma.array([9, 10], mask=[0, 1])):
        settings["window"]["fracture_emw_ppg"] = column
        with pytest.raises((TypeError, ValueError), match="fracture_emw_ppg"):
            router(cfg)
    settings["window"]["fracture_emw_ppg"] = np.array([9, 10], dtype=np.int32)
    summary = Path(router(cfg)["dual_gradient"]["summary_json"])
    saved = json.loads(summary.read_text(encoding="utf-8"))
    assert saved["step_ft"] == 50
    assert saved["window"]["fracture_emw_ppg"] == [9, 10]


def test_mud_line_ceiling_allows_equal_seawater_head_with_air_gap():
    # Water occupies 4900 ft. At 5000 ft the fixed head and fracture
    # ceiling after margin are both 8.55 * 4900 / 5000 = 8.379 ppg.
    screen = _screen(
        water_depth_ft=4900, air_gap_ft=100,
        window=DrillingWindow(depths_ft=[5000, 10000], pore_emw_ppg=[8, 11],
                              fracture_emw_ppg=[8.679, 14]),
    )
    assert screen.min_available_window_ppg("dual_gradient") > 0


def test_dgd_min_window_at_least_as_wide_with_feasible_mud_line():
    # The original profile clamps 8.6 + 0.3 ppg up to the mud line.
    assert _screen().min_available_window_ppg("dual_gradient") == float("-inf")
    s = _screen(window=_dgd_window())
    assert s.min_available_window_ppg("dual_gradient") >= s.min_available_window_ppg(
        "conventional"
    )


# -- casing strings ---------------------------------------------------------


def test_dgd_needs_fewer_or_equal_casing_strings():
    s = _screen()
    conv = s.casing_design("conventional")
    dgd = s.casing_design("dual_gradient")
    assert dgd.n_strings <= conv.n_strings


def _dgd_window():
    # Same profile with the top pore EMW at 8.15 ppg. Floor plus 0.3 ppg
    # kick margin at the mud line, 8.45 * 6636.7 = 56080 psi/0.052, stays
    # below the water head 8.55 * 6561.7 = 56102.5, so the floor does not
    # blow up just below the mud line.
    return DrillingWindow(
        depths_ft=[_DML + 50, _DML + 2000, _DML + 5000, _DML + 8000, _DML + 11000],
        pore_emw_ppg=[8.15, 9.2, 10.6, 12.4, 13.8],
        fracture_emw_ppg=[9.6, 11.4, 12.9, 14.4, 15.6],
    )


def _assert_sections_inside_window(screen, design, grid_step=250.0, step_ft=1.0):
    """Check every weight at each depth from its top shoe to its seat.

    The conventional grid starts one step below the mud line, so its first
    section is checked from that depth (the open gap above it predates
    the shared-shoe check).
    """
    top = screen.mud_line_depth_ft
    if design.mode == "conventional":
        top = screen._open_hole_grid(grid_step)[0]
    for seat, weight in zip(design.seat_depths_ft, design.section_mud_weights_ppg):
        depths = np.append(np.arange(top, seat, step_ft), seat)
        for depth in depths[depths > screen.mud_line_depth_ft]:
            lo, hi = screen.mud_weight_bounds(design.mode, float(depth))
            assert lo - 1e-9 <= weight <= hi + 1e-9, (depth, lo, weight, hi)
        top = seat


def test_dgd_rejected_when_no_weight_spans_the_first_shoe():
    # Second reader, round 5: 5000 ft water, no air gap, 2500 ft steps.
    # The first section stops at 5100 ft at 7.02 ppg. The pore maximum
    # at 5500 ft needs 7.34 ppg, but at 5101 ft the ceiling is
    # (8.5223 * 5101 - 8.55 * 5000) / 101 = 7.151013 ppg.
    window = DrillingWindow(depths_ft=[5000, 5100, 7500],
                            pore_emw_ppg=[8.24, 8.22, 7.74],
                            fracture_emw_ppg=[8.9, 8.822, 9.542])
    screen = _screen(water_depth_ft=5000, air_gap_ft=0, window=window)
    assert screen.mud_weight_bounds("dual_gradient", 5101)[1] == pytest.approx(
        (8.5223 * 5101 - 8.55 * 5000) / 101, rel=1e-12)
    assert screen.mud_weight_bounds("dual_gradient", 5500)[0] == pytest.approx(
        7.34, rel=1e-12)
    design = screen.casing_design("dual_gradient", 2500)
    assert design.window_violated
    assert design.n_strings == 0
    assert design.seat_depths_ft == design.section_mud_weights_ppg == []
    # A finer grid moves the first shoe to 5120 ft, where the ceiling
    # (8.528 * 5120 - 42750) / 120 = 7.6113 ppg admits 7.34 ppg.
    fine = screen.casing_design("dual_gradient", np.int32(10))
    assert not fine.window_violated
    assert fine.seat_depths_ft == pytest.approx([5120, 7500])
    assert fine.section_mud_weights_ppg[1] == pytest.approx(7.34, rel=1e-12)
    _assert_sections_inside_window(screen, fine, 10)
    _assert_sections_inside_window(screen, screen.casing_design("conventional", 10), 10)


def test_original_profile_dgd_rejected_at_250_ft():
    # At the 6686.7 ft profile point the floor is
    # (8.9 * 6686.7 - 8.55 * 6561.7) / 50 = 68.1819 ppg. 250 ft below the
    # mud line the fracture EMW is 9.6 + 1.8 * 200/1950 = 9.78462 ppg, so the
    # ceiling is (9.48462 * 6886.7 - 56102.535) / 250 = 36.86 ppg. No
    # constant weight runs from a 6686.7 ft shoe to the next grid depth.
    s = _screen()
    assert s.mud_weight_bounds("dual_gradient", _DML + 50)[0] == pytest.approx(68.1819)
    assert s.mud_weight_bounds("dual_gradient", _DML + 250)[1] == pytest.approx(
        36.86, abs=5e-3)
    design = s.casing_design("dual_gradient")
    assert design.window_violated and design.n_strings == 0


def test_dgd_strictly_fewer_strings_in_narrow_window():
    s = _screen(window=_dgd_window())
    conv = s.casing_design("conventional")
    dgd = s.casing_design("dual_gradient")
    assert dgd.n_strings < conv.n_strings
    # window stays open for both modes with these inputs
    assert not conv.window_violated
    assert not dgd.window_violated
    # seats are ordered and reach TD
    assert conv.seat_depths_ft == sorted(conv.seat_depths_ft)
    assert conv.seat_depths_ft[-1] == pytest.approx(s.window.td_ft)
    assert dgd.seat_depths_ft[-1] == pytest.approx(s.window.td_ft)
    _assert_sections_inside_window(s, conv)
    _assert_sections_inside_window(s, dgd)


# -- riser margin -----------------------------------------------------------


def test_riser_margin_equals_dual_gradient_emw():
    """Losing the riser replaces mud above the mud line with seawater, i.e. the
    BHP falls to the dual-gradient value."""
    s = _screen()
    mw = 12.4
    rm = s.riser_margin(mw)
    assert rm.emw_after_riser_loss_ppg == pytest.approx(
        s.emw_dual_gradient(s.window.td_ft, mw)
    )


def test_deepwater_conventional_lacks_riser_margin():
    """In this narrow deepwater window the conventional operating mud cannot
    keep the well dead if the riser is lost (classic deepwater problem)."""
    s = _screen()
    rm = s.riser_margin(12.4)
    assert rm.margin_ppg < 0.0
    assert rm.well_dead_after_loss is False


def test_riser_margin_well_dead_when_emw_exceeds_pore():
    s = _screen()
    # A very heavy deep mud restores the dual-gradient EMW above pore at TD.
    rm = s.riser_margin(20.0)
    assert rm.well_dead_after_loss is True
    assert rm.margin_ppg >= 0.0


# -- validation -------------------------------------------------------------


def test_window_rejects_fracture_below_pore():
    with pytest.raises(ValueError):
        DrillingWindow(
            depths_ft=[7000.0, 9000.0],
            pore_emw_ppg=[9.0, 10.0],
            fracture_emw_ppg=[8.5, 11.0],
        )


def test_screen_rejects_td_above_mud_line():
    w = DrillingWindow(
        depths_ft=[100.0, 500.0],
        pore_emw_ppg=[8.6, 8.7],
        fracture_emw_ppg=[9.0, 9.5],
    )
    with pytest.raises(ValueError):
        DualGradientScreen(water_depth_ft=_WATER_DEPTH, window=w)


# -- router (direct, not via engine.py) -------------------------------------


def test_router_runs_and_writes_summary(tmp_path):
    cfg = {
        "_config_dir_path": str(tmp_path),
        "dual_gradient": {
            "geometry": {
                "water_depth_ft": _WATER_DEPTH,
                "air_gap_ft": _AIR_GAP,
                "seawater_emw_ppg": SEAWATER_EMW_PPG,
            },
            "window": {
                "depths_ft": [_DML + 50, _DML + 2000, _DML + 5000, _DML + 8000, _DML + 11000],
                "pore_emw_ppg": _dgd_window().pore_emw_ppg,
                "fracture_emw_ppg": [9.6, 11.4, 12.9, 14.4, 15.6],
            },
            "margins": {"kick_margin_ppg": 0.3, "fracture_margin_ppg": 0.3},
            "step_ft": 250.0,
            "mud_weight_ppg": 12.4,
            "outputs": {"directory": "results/dual_gradient"},
        },
    }
    out = router(cfg)
    result = out["dual_gradient"]["result"]

    cd = result["casing_design"]
    assert cd["dual_gradient"]["n_strings"] < cd["conventional"]["n_strings"]
    assert cd["strings_saved_by_dgd"] == (
        cd["conventional"]["n_strings"] - cd["dual_gradient"]["n_strings"]
    )
    assert (
        result["min_window_ppg"]["dual_gradient"]
        >= result["min_window_ppg"]["conventional"]
    )
    assert result["riser_margin"]["conventional"]["well_dead_after_loss"] is False

    summary_path = Path(out["dual_gradient"]["summary_json"])
    assert summary_path.exists()
    assert summary_path.name == "dual_gradient_summary.json"
    assert list(tmp_path.rglob("*.json")) == [summary_path]
    saved = json.loads(summary_path.read_text(encoding="utf-8"))
    assert saved["calculation"] == "dual_gradient"
    assert saved["result"] == result
    saved_result = saved["result"]
    for key in ("mud_line_depth_ft", "td_ft", "operating_mud_weight_ppg"):
        assert key in saved_result and saved_result[key] is not None
    for mode in ("conventional", "dual_gradient"):
        casing = saved_result["casing_design"][mode]
        for key in ("seat_depths_ft", "section_mud_weights_ppg"):
            assert key in casing and len(casing[key]) == casing["n_strings"]
            assert all(value is not None for value in casing[key])
        assert saved_result["min_window_ppg"][mode] is not None
    margin_fields = {
        "depth_ft", "mud_weight_ppg", "pore_emw_ppg",
        "emw_after_riser_loss_ppg", "margin_ppg",
    }
    margin = saved_result["riser_margin"]["conventional"]
    assert margin_fields <= margin.keys()
    assert all(margin[key] is not None for key in margin_fields)
    profile_fields = {
        "depth_ft", "pore_emw_ppg", "fracture_emw_ppg",
        "emw_conventional_ppg", "emw_dual_gradient_ppg",
        "bhp_conventional_psi", "bhp_dual_gradient_psi",
    }
    assert saved_result["pressure_profile"]
    for point in saved_result["pressure_profile"]:
        assert profile_fields <= point.keys()
        assert all(point[key] is not None for key in profile_fields)


def test_router_accepts_linear_gradient_block(tmp_path):
    cfg = {
        "_config_dir_path": str(tmp_path),
        "dual_gradient": {
            "geometry": {"water_depth_ft": _WATER_DEPTH, "air_gap_ft": _AIR_GAP},
            "window": {
                "gradients": {
                    "top_depth_ft": _DML + 50,
                    "bottom_depth_ft": _DML + 11000,
                    "pore_top_ppg": 8.15,  # as _dgd_window()
                    "pore_bottom_ppg": 13.8,
                    "fracture_top_ppg": 9.6,
                    "fracture_bottom_ppg": 15.6,
                }
            },
        },
    }
    out = router(cfg)
    assert out["dual_gradient"]["result"]["casing_design"]["dual_gradient"][
        "n_strings"
    ] >= 1


def test_example_input_yaml_parses_and_runs(tmp_path):
    cfg = yaml.safe_load(INPUT_YML.read_text())
    cfg["_config_dir_path"] = str(tmp_path)
    assert cfg["basename"] == "dual_gradient"
    out = router(cfg)
    cd = out["dual_gradient"]["result"]["casing_design"]
    # At 6636.7 ft the pore head is (8.9 + 0.6 * 25/1950) * 6636.7
    # = 59117.68 ft·ppg, above the 56102.535 ft·ppg seawater head.
    assert cd["dual_gradient"]["window_violated"]
    assert cd["dual_gradient"]["n_strings"] == 0
    assert cd["strings_saved_by_dgd"] is None


# Hydrostatic reference: SLB Energy Glossary, "hydrostatic pressure",
# drilling definition (undated web edition, accessed 2026-10-22):
# https://glossary.slb.com/en/terms/h/hydrostatic_pressure
# The opened source states 0.052 psi/(ppg*ft). All other values below are
# specified synthetic inputs or arithmetic, not seawater/operating defaults.
def _hand_window():
    return DrillingWindow.from_gradients(
        top_depth_ft=2_000.0, bottom_depth_ft=4_000.0,
        pore_top_ppg=10.0, pore_bottom_ppg=12.0,
        fracture_top_ppg=14.0, fracture_bottom_ppg=18.0,
    )


@pytest.mark.parametrize(
    "depth, pore, fracture",
    [(1_000, 10.0, 14.0), (2_000, 10.0, 14.0), (2_500, 10.5, 15.0),
     (3_000, 11.0, 16.0), (4_000, 12.0, 18.0), (5_000, 12.0, 18.0)],
)
def test_window_hand_interpolation_and_endpoint_clamping(depth, pore, fracture):
    """Linear interpolation is defined by fractional distance between points.

    At 2500 ft, fraction = 500/2000 = 1/4: pore = 10 + 2/4 = 10.5 ppg;
    fracture = 14 + 4/4 = 15 ppg. Midpoint values are 11 and 16 ppg.
    Outside [2000, 4000] the endpoint is held, rather than extrapolated.
    These dyadic hand values are exact; relative 1e-12 allows roundoff.
    """
    window = _hand_window()
    assert window.td_ft == 4_000.0
    assert window.pore_at(depth) == pytest.approx(pore, rel=1e-12)
    assert window.fracture_at(depth) == pytest.approx(fracture, rel=1e-12)


def _hand_screen():
    return DualGradientScreen(
        water_depth_ft=1_000.0, air_gap_ft=0.0, seawater_emw_ppg=8.0,
        window=_hand_window(), kick_margin_ppg=0.5, fracture_margin_ppg=1.0,
    )


def test_pressure_point_from_two_hand_hydrostatic_columns():
    """SLB conversion: conventional 16*2000*0.052 = 1664 psi.

    Dual: upper 8*1000*0.052 = 416 psi, lower 16*1000*0.052 = 832 psi;
    sum = 1248 psi, EMW = 1248/(2000*0.052) = 12 ppg.
    Relative 1e-12 checks arithmetic using the published rounded conversion;
    it does not compare against a higher-precision SI conversion.
    """
    screen = _hand_screen()
    point = screen.pressure_point(2_000.0, 16.0).as_dict()
    assert point == pytest.approx({
        "depth_ft": 2_000.0, "pore_emw_ppg": 10.0, "fracture_emw_ppg": 14.0,
        "emw_conventional_ppg": 16.0, "emw_dual_gradient_ppg": 12.0,
        "bhp_conventional_psi": 1_664.0, "bhp_dual_gradient_psi": 1_248.0,
    }, rel=1e-12)
    assert screen.bhp_conventional(2_000, 16) == pytest.approx(1_664, rel=1e-12)
    assert screen.bhp_dual_gradient(1_000, 16) == pytest.approx(416, rel=1e-12)


def test_mud_weight_bounds_from_hand_pressure_balance():
    """At 2000 ft the admissible EMW band is [10+.5, 14-1] = [10.5,13].

    Upper-column density is specified as 8 ppg over half the depth.
    Thus lower MW = 2*EMW - 8: bounds [13,18], width 5 ppg.
    Conventional width = 13 - 10.5 = 2.5 ppg. Relative 1e-12 allows roundoff.
    """
    screen = _hand_screen()
    assert screen.mud_weight_bounds("conventional", 2_000) == pytest.approx(
        (10.5, 13.0), rel=1e-12,
    )
    assert screen.mud_weight_bounds("dual_gradient", 2_000) == pytest.approx(
        (13.0, 18.0), rel=1e-12,
    )
    assert screen.available_window_ppg("conventional", 2_000) == pytest.approx(
        2.5, rel=1e-12,
    )
    assert screen.available_window_ppg("dual_gradient", 2_000) == pytest.approx(
        5.0, rel=1e-12,
    )


@pytest.mark.parametrize(
    "mud, after, margin, dead", [(16.0, 12.0, 2.0, True),
                                  (12.0, 10.0, 0.0, True),
                                  (8.0, 8.0, -2.0, False)],
)
def test_riser_margin_fields_against_hand_density_balance(mud, after, margin, dead):
    """Equal-length columns give EMW = (8 + mud)/2, margin = EMW - 10.

    At mud 16, 12 and 8 ppg, after-loss EMW is 12, 10 and 8 ppg,
    respectively; margins are +2, 0 and -2 ppg. Relative 1e-12 allows roundoff.
    This checks the implemented static pore-pressure criterion only.
    """
    result = _hand_screen().riser_margin(mud, 2_000.0)
    assert result.depth_ft == 2_000.0
    assert result.mud_weight_ppg == mud
    assert result.pore_emw_ppg == 10.0
    assert result.emw_after_riser_loss_ppg == pytest.approx(after, rel=1e-12)
    assert result.margin_ppg == pytest.approx(margin, rel=1e-12, abs=1e-12)
    assert result.well_dead_after_loss is dead
    assert result.as_dict()["margin_ppg"] == pytest.approx(margin, abs=1e-12)


# -- issue #6345: the air gap holds air, not seawater ------------------------
# Field-unit hydrostatic, 0.052 psi/(ppg*ft) (SLB glossary, above). The IADC
# WellSharp formula sheet (field units) writes riser margin with seawater over
# the water depth and the denominator TVD - water depth - air gap. Inputs are
# the scored benchmark cases of PR #6361; values below are hand arithmetic.
def _air_gap_screen():
    window = DrillingWindow(
        depths_ft=[5_075.0, 20_000.0],
        pore_emw_ppg=[8.6, 14.0],
        fracture_emw_ppg=[9.0, 16.5],
    )
    return DualGradientScreen(
        water_depth_ft=5_000.0, air_gap_ft=75.0, seawater_emw_ppg=8.55,
        window=window,
    )


def test_bhp_dual_gradient_air_gap_is_not_seawater():
    """0.052 * (8.55 * 5000 + 14.0 * (15000 - 5075))
    = 0.052 * (42750 + 138950) = 0.052 * 181700 = 9448.4 psi.
    Main gave 9481.745 psi: the extra 0.052 * 8.55 * 75 = 33.345 psi.
    """
    s = _air_gap_screen()
    assert s.bhp_dual_gradient(15_000.0, 14.0) == pytest.approx(9_448.4, rel=1e-12)


def test_riser_margin_air_gap_is_not_seawater():
    """EMW after loss = (8.55 * 5000 + 15.87 * 14925) / 20000
    = (42750 + 236859.75) / 20000 = 13.9804875 ppg < pore 14.0 ppg,
    margin -0.0195125 ppg: the well is NOT dead. Main reported +0.0126, dead.
    Mud weight to stay dead = (14.0 * 20000 - 42750) / 14925 = 15.8961 ppg.
    """
    s = _air_gap_screen()
    rm = s.riser_margin(15.87)
    assert rm.emw_after_riser_loss_ppg == pytest.approx(13.9804875, rel=1e-12)
    assert rm.margin_ppg == pytest.approx(-0.0195125, rel=1e-9)
    assert rm.well_dead_after_loss is False
    required = (14.0 * 20_000 - 8.55 * 5_000) / 14_925
    assert required == pytest.approx(15.8961474, rel=1e-8)
    assert s.riser_margin(required).margin_ppg == pytest.approx(0.0, abs=1e-12)


def test_dgd_mud_weight_bound_air_gap_is_not_seawater():
    """At TD, pore + kick margin = 14.3 ppg:
    lo = (14.3 * 20000 - 8.55 * 5000) / 14925 = 243250 / 14925 = 16.29816 ppg.
    Fracture - margin = 16.2 ppg:
    hi = (16.2 * 20000 - 42750) / 14925 = 281250 / 14925 = 18.84422 ppg.
    """
    lo, hi = _air_gap_screen().mud_weight_bounds("dual_gradient", 20_000.0)
    assert lo == pytest.approx(243_250 / 14_925, rel=1e-12)
    assert hi == pytest.approx(281_250 / 14_925, rel=1e-12)


def test_zero_air_gap_matches_closed_form():
    """With air_gap_ft = 0 the mud line is the water depth and nothing moves."""
    window = DrillingWindow(
        depths_ft=[5_000.0, 20_000.0], pore_emw_ppg=[8.6, 14.0],
        fracture_emw_ppg=[9.0, 16.5],
    )
    s = DualGradientScreen(
        water_depth_ft=5_000.0, air_gap_ft=0.0, seawater_emw_ppg=8.55, window=window,
    )
    assert s.bhp_dual_gradient(15_000.0, 14.0) == pytest.approx(
        0.052 * (8.55 * 5_000 + 14.0 * 10_000), rel=1e-12,
    )


# -- issue #6346: NaN inputs are refused -------------------------------------
_NAN = float("nan")


@pytest.mark.parametrize(
    "field", ["water_depth_ft", "air_gap_ft", "seawater_emw_ppg",
              "kick_margin_ppg", "fracture_margin_ppg"],
)
@pytest.mark.parametrize("bad", [_NAN, float("inf")])
def test_screen_refuses_non_finite_constructor_input(field, bad):
    with pytest.raises(ValueError, match=field):
        _screen(**{field: bad})


@pytest.mark.parametrize("array", ["depths_ft", "pore_emw_ppg", "fracture_emw_ppg"])
def test_window_refuses_nan_entry(array):
    base = {
        "depths_ft": [6_000.0, 9_000.0],
        "pore_emw_ppg": [9.0, 10.0],
        "fracture_emw_ppg": [11.0, 12.0],
    }
    base[array] = [base[array][0], _NAN]
    with pytest.raises(ValueError, match=array):
        DrillingWindow(**base)


@pytest.mark.parametrize("mode", ["conventional", "dual_gradient"])
def test_nan_step_refused_not_one_string_design(mode):
    """Main returned n_strings = 1, seat at TD and no violation for NaN."""
    s = _screen()
    with pytest.raises(ValueError, match="step_ft"):
        s.casing_design(mode, step_ft=_NAN)
    with pytest.raises(ValueError, match="step_ft"):
        s.min_available_window_ppg(mode, step_ft=_NAN)


def test_riser_margin_refuses_nan_mud_weight_and_depth():
    s = _screen()
    with pytest.raises(ValueError, match="mud_weight_ppg"):
        s.riser_margin(_NAN)
    with pytest.raises(ValueError, match="depth_ft"):
        s.riser_margin(12.4, depth_ft=_NAN)


@pytest.mark.parametrize(
    "call",
    [lambda s: s.bhp_dual_gradient(_NAN, 12.0),
     lambda s: s.bhp_dual_gradient(9_000.0, _NAN),
     lambda s: s.emw_dual_gradient(_NAN, 12.0),
     lambda s: s.bhp_conventional(9_000.0, _NAN),
     lambda s: s.mud_weight_bounds("dual_gradient", _NAN)],
)
def test_profile_calls_refuse_nan(call):
    with pytest.raises(ValueError):
        call(_screen())


def test_numpy_scalars_accepted():
    np = pytest.importorskip("numpy")
    s = _screen(water_depth_ft=np.float64(_WATER_DEPTH), air_gap_ft=np.int64(75))
    assert s.mud_line_depth_ft == pytest.approx(_DML)


# -- rig floor (depth 0): second-reader round 2, point 1 ---------------------


def test_emw_dual_gradient_at_rig_floor_inside_air_gap_is_zero():
    """Depth 0 sits in the air gap: air column, BHP 0, so EMW 0.0 (no raise)."""
    np = pytest.importorskip("numpy")
    s = _screen()
    assert s.bhp_dual_gradient(0.0, 14.0) == 0.0
    assert s.emw_dual_gradient(0.0, 14.0) == 0.0
    assert s.emw_dual_gradient(np.int32(0), 14.0) == 0.0
    assert s.emw_dual_gradient(_AIR_GAP, 14.0) == 0.0
    point = s.pressure_point(0.0, 14.0)
    assert point.emw_dual_gradient_ppg == 0.0
    assert point.bhp_dual_gradient_psi == 0.0


def test_emw_dual_gradient_at_rig_floor_no_air_gap_is_seawater_limit():
    s = _screen(air_gap_ft=0.0)
    assert s.emw_dual_gradient(0.0, 14.0) == SEAWATER_EMW_PPG
    # continuous with the closed form just below the floor
    assert s.emw_dual_gradient(1e-9, 14.0) == pytest.approx(SEAWATER_EMW_PPG)


def test_emw_dual_gradient_rig_floor_still_refuses_bad_inputs():
    s = _screen()
    with pytest.raises(ValueError, match="depth_ft"):
        s.emw_dual_gradient(-1.0, 14.0)
    with pytest.raises(ValueError, match="mud_weight_ppg"):
        s.emw_dual_gradient(0.0, _NAN)


def test_router_runs_with_window_starting_at_rig_floor(tmp_path):
    """Example workflow with depth 0 prepended: main ran, round-1 head raised."""
    cfg = yaml.safe_load(INPUT_YML.read_text())
    cfg["_config_dir_path"] = str(tmp_path)
    win = cfg["dual_gradient"]["window"]
    win["depths_ft"] = [0.0] + win["depths_ft"]
    win["pore_emw_ppg"] = [8.55] + win["pore_emw_ppg"]
    win["fracture_emw_ppg"] = [8.6] + win["fracture_emw_ppg"]
    out = router(cfg)
    result = out["dual_gradient"]["result"]
    # Prepending the rig floor does not change the mud-line head deficit.
    assert result["casing_design"]["dual_gradient"]["n_strings"] == 0
    assert result["casing_design"]["strings_saved_by_dgd"] is None
    first = result["pressure_profile"][0]
    assert first["depth_ft"] == 0.0
    assert first["emw_dual_gradient_ppg"] == 0.0
    # riser margin at TD is unchanged by the extra shallow point:
    # (8.55*6561.7 + 12.4*(17561.7-6636.7)) / 17561.7 = 191572.535/17561.7
    assert result["riser_margin"]["conventional"]["emw_after_riser_loss_ppg"] == (
        pytest.approx(191572.535 / 17561.7, rel=1e-12)
    )


@pytest.mark.parametrize("mode", ["conventional", "dual_gradient"])
def test_profile_depth_inside_first_step_is_screened(mode):
    # #7856 F3: the grid began one step below the mud line and kept only the supplied
    # depths at or below that start, so a profile point 100 ft below the mud line was
    # never screened. Conventional window there, by hand: (8.7 - 0.3) - (8.6 + 0.3) = -0.5 ppg.
    # The first grid point (DML + 250) interpolates to pore 8.6667 / fracture 9.5667: +0.3 ppg.
    window = DrillingWindow(
        depths_ft=[_DML + 100, _DML + 325, _DML + 5000],
        pore_emw_ppg=[8.6, 8.7, 10.0],
        fracture_emw_ppg=[8.7, 10.0, 12.0],
    )
    s = _screen(window=window)
    assert _DML + 100 in s._open_hole_grid(250, mode)
    if mode == "conventional":
        assert s.min_available_window_ppg(mode) == pytest.approx(-0.5, abs=1e-12)
    else:
        # The local gap is -0.5 * 6736.7 / 100. Above this knot the clamped
        # ceiling head 8.4 * 6636.7 = 55748.28 falls short of 56102.535 ft·ppg.
        assert s.available_window_ppg(mode, _DML + 100) == pytest.approx(-33.6835)
        assert s.min_available_window_ppg(mode) == float("-inf")
    assert s.casing_design(mode).window_violated
