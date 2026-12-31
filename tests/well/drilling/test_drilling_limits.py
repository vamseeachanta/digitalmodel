"""Synthetic drilling examples with independent column and factor calculations."""

import inspect
import math

import numpy as np
import pytest

from digitalmodel.well.drilling import dual_gradient as dg
from digitalmodel.well.drilling import pore_pressure as pp
from digitalmodel.well.drilling import rop_models as rop
from digitalmodel.well.drilling.cementing import PrimaryCementing
from digitalmodel.well.drilling.hydraulics import WellboreHydraulics
from digitalmodel.well.drilling.swab_surge import SwabSurge
from digitalmodel.well.drilling.well_bore_design import WellDesign


def test_cement_head():
    job = PrimaryCementing(8.5, 7, 6, np.int16(10000), np.int16(9900))
    result = job.placement_pressures(
        target_top_of_cement_ft=4000, spacer_length_ft=500, mud_ppg=10,
        spacer_ppg=12, slurry_ppg=15, displacement_ppg=10, fracture_gradient_ppg=12,
    )
    assert result.annulus_shoe_psi == pytest.approx(131000 * 12 / 231)
    assert result.fracture_margin_psi == pytest.approx(-11000 * 12 / 231)


def screen(depth, pore, frac, margin=.3):
    return dg.DualGradientScreen(
        water_depth_ft=5000, air_gap_ft=0, seawater_emw_ppg=8.55,
        kick_margin_ppg=margin, fracture_margin_ppg=margin,
        window=dg.DrillingWindow(depths_ft=depth, pore_emw_ppg=pore, fracture_emw_ppg=frac),
    )


def test_riser_underbalance(tmp_path):
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": {"water_depth_ft": 5000, "air_gap_ft": 0, "seawater_emw_ppg": 8.55},
        "window": {"depths_ft": [5000, 10000], "pore_emw_ppg": [8.55, 12],
                   "fracture_emw_ppg": [9, 14]}, "mud_weight_ppg": 12,
    }}
    result = dg.router(cfg)["dual_gradient"]["result"]["riser_margin"]
    assert result["conventional"]["margin_ppg"] == pytest.approx(-1.725)
    assert result["dual_gradient_inherently_safe"] is False


def test_shallow_knot():
    s = screen([5000, 5100, 5250, 6000], [8.55, 8.8, 8.8, 9], [9.3, 9, 9.8, 10])
    assert s.min_available_window_ppg("conventional") == pytest.approx(-.4)
    assert s.casing_design("conventional").window_violated


def test_seawater_exceeds_shallow_fracture_ceiling(tmp_path):
    geometry = {"water_depth_ft": np.int32(5000), "air_gap_ft": 0, "seawater_emw_ppg": 8.55}
    profile = {
        "depths_ft": [5050, 5500, 10000],
        "pore_emw_ppg": [8.05, 8.55, 11],
        "fracture_emw_ppg": [8.7, 9.5, 14],
    }
    s = dg.DualGradientScreen(**geometry, window=dg.DrillingWindow(**profile))
    # SLB Energy Glossary, hydrostatic pressure. The 50 ft below the mud
    # line would have to remove 17.16 psi, requiring at most -6.60 ppg.
    assert .052 * (8.55 * 5000 - (8.7 - .3) * 5050) == pytest.approx(17.16)
    design = s.casing_design("dual_gradient")
    assert design.window_violated
    assert design.n_strings == 0
    assert design.seat_depths_ft == design.section_mud_weights_ppg == []
    assert s.available_window_ppg("dual_gradient", 5050) == pytest.approx(-6.6)
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": geometry, "window": profile,
    }}
    result = dg.router(cfg)["dual_gradient"]["result"]
    assert result["casing_design"]["dual_gradient"] == design.as_dict()
    assert result["casing_design"]["strings_saved_by_dgd"] is None
    assert result["min_window_ppg"]["dual_gradient"] == pytest.approx(-6.6)


@pytest.mark.parametrize("shallow", [True, False], ids=["unattainable", "ordinary"])
def test_dgd_usable_mud_range(shallow, tmp_path):
    geometry = {"water_depth_ft": np.int32(5000), "air_gap_ft": 0}
    if shallow:
        profile = {"depths_ft": [5000, 5025, 10000], "pore_emw_ppg": [8.2, 8.5, 11],
                   "fracture_emw_ppg": [9, 9.5, 14]}
        # SLB hydrostatic pressure. The 25 ft column must supply 76.44 psi.
        assert .052 * (8.8 * 5025 - 8.55 * 5000) == pytest.approx(76.44)
        assert 76.44 / (.052 * 25) == pytest.approx(58.8)
        expected, saved = [], None
    else:
        profile = {"depths_ft": [5000, 5050], "pore_emw_ppg": [8.05, 8.05],
                   "fracture_emw_ppg": [9.5, 9.5]}
        # The 74.2 ppg pressure ceiling is not a mud recommendation.
        assert (9.2 * 5050 - 8.55 * 5000) / 50 == pytest.approx(74.2)
        assert 8.35 < (8.55 * 5000 + 8.33 * 50) / 5050 < 9.2
        expected, saved = [8.33], 0
    s = dg.DualGradientScreen(**geometry, window=dg.DrillingWindow(**profile))
    design = s.casing_design("dual_gradient")
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": geometry, "window": profile,
    }}
    casing = dg.router(cfg)["dual_gradient"]["result"]["casing_design"]
    assert casing["dual_gradient"] == design.as_dict()
    assert design.section_mud_weights_ppg == expected
    assert design.window_violated is shallow
    assert design.n_strings == len(expected)
    assert design.seat_depths_ft == ([] if shallow else [5050])
    assert casing["strings_saved_by_dgd"] == saved
    assert s._interval_feasible("dual_gradient", [5000, profile["depths_ft"][1]]) == (
        (False, 0.0) if shallow else (True, 8.33)
    )


@pytest.mark.parametrize("step", [250, np.int32(1000), 6000])
def test_dgd_minimum_includes_mud_line_limit(step, tmp_path):
    geometry = {"water_depth_ft": 5000, "air_gap_ft": 0}
    profile = {"depths_ft": [5000, 6000, 10000], "pore_emw_ppg": [8.25, 8.25, 10],
               "fracture_emw_ppg": [8.85, 9.33, 14]}
    s = dg.DualGradientScreen(**geometry, window=dg.DrillingWindow(**profile))
    # Both bounds start at 8.55. Width at x ft below is .00048 * (5000 + x).
    assert s.available_window_ppg("dual_gradient", 5050) == pytest.approx(2.424)
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": geometry, "window": profile, "step_ft": step,
    }}
    result = dg.router(cfg)["dual_gradient"]["result"]
    assert s.min_available_window_ppg("dual_gradient", step) == pytest.approx(2.4)
    assert result["min_window_ppg"]["dual_gradient"] == pytest.approx(2.4)


@pytest.mark.parametrize("edge, outside", [(8.33, 8.32), (18.99, 19.0)])
def test_dgd_weight_endpoints(edge, outside):
    # At 10000 ft the two columns have equal length. Make the TD ceiling
    # or floor bind exactly at the assumed endpoint, then move it outside.
    for weight in (edge, outside):
        emw = (8.55 + weight) / 2
        pore, frac = ([7, 7], [9, emw]) if edge == 8.33 else ([8, emw], [16, 16])
        s = screen([5000, 10000], pore, frac, margin=0)
        design = s.casing_design("dual_gradient")
        if weight == edge:
            assert design.section_mud_weights_ppg == pytest.approx([edge])
        else:
            assert design.window_violated
        assert s._interval_feasible("dual_gradient", [5000, 10000])[0] == (weight == edge)


def test_zero_ceiling_cannot_supply_positive_mud():
    # 7.6 * 5625 = 8.55 * 5000. Even the lightest positive mud adds head.
    s = screen([5000, 5625, 6000], [7, 7, 7], [9, 7.6, 8], margin=0)
    assert s.casing_design("dual_gradient", step_ft=1000).window_violated
    assert not s._interval_feasible("dual_gradient", [5625])[0]


def test_band_straddling_zero_supplies_usable_mud():
    s = screen([5000, 5250, 5500], [7, 7, 7], [9, 9, 9], margin=0)
    # At TD the limit is (9 * 5500 - 8.55 * 5000) / 500 = 13.5 ppg.
    design = s.casing_design("dual_gradient")
    assert not design.window_violated
    mud, = design.section_mud_weights_ppg
    assert 0 < mud <= 13.5
    ok, weight = s._interval_feasible("dual_gradient", np.array([5250, 5500], dtype=np.int32))
    assert ok and 0 < weight <= 13.5
    for depth in (5250, 5500):
        assert 7 <= s.emw_dual_gradient(depth, mud) <= 9


@pytest.mark.parametrize("top, fracture", [(5000, 9.15), (4900, 9.1)])
@pytest.mark.parametrize("step", [50, 250, 6000])
def test_conventional_mud_line_limits_first_section(top, fracture, step, tmp_path):
    geometry = {"water_depth_ft": 5000, "air_gap_ft": 0}
    profile = {
        "depths_ft": [top, 5500, 10000],
        "pore_emw_ppg": [8.55, 8.55, 11.2],
        "fracture_emw_ppg": [fracture, 9.4, 14],
    }
    s = dg.DualGradientScreen(**geometry, fracture_margin_ppg=0, window=dg.DrillingWindow(**profile))
    design = s.casing_design("conventional", step_ft=np.int32(step))
    # FG at the mud line is 9.15. From 5500 ft pore + kick rises by
    # 2.65 ppg over 4500 ft, starting at 8.85 ppg.
    assert not design.window_violated
    assert design.n_strings == 4
    assert design.seat_depths_ft[0] == pytest.approx(5500 + .3 * 4500 / 2.65)
    mud = design.section_mud_weights_ppg[0]
    assert mud == pytest.approx(9.15)
    assert s.bhp_conventional(5050, mud) == pytest.approx(2402.79)
    assert s.min_available_window_ppg("conventional", step) == pytest.approx(.3)
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": geometry, "window": profile, "step_ft": step,
        "margins": {"fracture_margin_ppg": 0},
    }}
    result = dg.router(cfg)["dual_gradient"]["result"]
    assert result["casing_design"]["conventional"] == design.as_dict()


def test_shoe_overlap():
    s = screen([5000, 5250, 5500, 5750], [9, 9, 10, 11], [10.5, 10.5, 11.7, 12.5])
    result = s.casing_design("conventional")
    # Pore + .3 reaches the 10.2 ppg ceiling at 5250 + .9 * 250.
    assert not result.window_violated
    assert result.seat_depths_ft == pytest.approx([5475, 5745, 5750])
    assert result.section_mud_weights_ppg[0] == pytest.approx(10.2)
    for shoe, mud in zip(result.seat_depths_ft, result.section_mud_weights_ppg[1:]):
        assert mud <= s.window.fracture_at(shoe) - .3 + 1e-9


def test_interior_fracture_minimum():
    s = screen([5000, 6000, 7000], [8.55, 9, 9.74], [8.75, 9.25, 9.75], 0)
    result = s.casing_design("dual_gradient", step_ft=1000)
    assert result.n_strings == 2 and not result.window_violated
    # FG = 8.75 + .0005*x, x = depth below mud line.
    x = math.sqrt(5000 * .2 / .0005)
    assert result.section_mud_weights_ppg[0] == pytest.approx(11.25 + .001 * x)


def test_fixed_seawater_head():
    s = screen([5000, 10000], [8.55, 12], [9.5, 14])
    lo, hi = s.mud_weight_bounds("dual_gradient", 5000)
    assert lo > hi
    assert s.casing_design("dual_gradient").window_violated
    balanced = screen([5000, 10000], [8.55, 12], [9.5, 14], margin=0)
    assert balanced.mud_weight_bounds("dual_gradient", 5000) == (-math.inf, math.inf)


def test_mud_line_between_knots_matches_explicit_knot(tmp_path):
    geometry = {"water_depth_ft": 5000, "air_gap_ft": 75, "seawater_emw_ppg": 8.55}
    designs = []
    for depths in ([5000, 5500, 10000], [5000, 5075, 5500, 10000]):
        profile = {
            "depths_ft": depths,
            "pore_emw_ppg": [8.45] * (len(depths) - 1) + [11],
            "fracture_emw_ppg": [9.5] * (len(depths) - 1) + [14],
        }
        s = dg.DualGradientScreen(**geometry, window=dg.DrillingWindow(**profile))
        # Seawater covers 5000 ft. Pore plus kick margin covers 5075 ft.
        assert s.bhp_dual_gradient(5075, 15.375) == pytest.approx(2223)
        assert .052 * 8.75 * 5075 - 2223 == pytest.approx(86.125)
        assert s.mud_weight_bounds("dual_gradient", 5075) == (math.inf, -math.inf)
        direct = s.casing_design("dual_gradient", step_ft=np.int32(250)).as_dict()
        cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
            "geometry": geometry, "window": profile,
        }}
        result = dg.router(cfg)["dual_gradient"]["result"]["casing_design"]
        assert result["dual_gradient"] == direct
        designs.append(direct)
    assert designs[0] == designs[1]
    assert designs[0]["window_violated"] is True


def test_mud_line_check_respects_profile_coverage():
    # At 5075 ft the interpolated pore is 8.0, so the 8.3 ppg lower
    # bound fits. Starting at 5500 ft leaves the mud line unverified.
    for top in (5000, 5500):
        window = dg.DrillingWindow(
            depths_ft=[top, 6000, 10000],
            pore_emw_ppg=[7.925 if top == 5000 else 8.45, 8.925, 11],
            fracture_emw_ppg=[10, 10, 14],
        )
        s = dg.DualGradientScreen(water_depth_ft=np.int32(5000), window=window)
        assert s.casing_design("dual_gradient").window_violated == (top > 5075)


def test_dual_gradient_requires_mud_line_coverage(tmp_path):
    # At 5075 ft seawater falls short by 0.052 * (8.75 * 5075 - 42750)
    # = 86.125 psi. Moving the first sample deeper cannot prove coverage.
    for top in (5075, 5075.001, 5076, 5100):
        geometry = {"water_depth_ft": np.int32(5000)}
        profile = {"depths_ft": [top, 10000], "pore_emw_ppg": [8.45, 11],
                   "fracture_emw_ppg": [9.5, 14]}
        s = dg.DualGradientScreen(**geometry, window=dg.DrillingWindow(**profile))
        design = s.casing_design("dual_gradient")
        assert design.window_violated, top
        assert design.n_strings == 0
        assert design.seat_depths_ft == design.section_mud_weights_ppg == []
        cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
            "geometry": geometry, "window": profile,
        }}
        casing = dg.router(cfg)["dual_gradient"]["result"]["casing_design"]
        assert casing["dual_gradient"] == design.as_dict()
        assert casing["strings_saved_by_dgd"] is None
        assert not casing["conventional"]["window_violated"]


@pytest.mark.parametrize("step", [250, 2000])
def test_dual_gradient_mud_line_fracture_limit(step, tmp_path):
    geometry = {"water_depth_ft": 5000, "air_gap_ft": 0}
    margins = {"kick_margin_ppg": .25, "fracture_margin_ppg": 0}
    profile = {"depths_ft": [5000, 9000, 10000], "pore_emw_ppg": [8, 9.3, 10.65],
               "fracture_emw_ppg": [8.55, 10.95, 12.8]}
    s = dg.DualGradientScreen(**geometry, **margins, window=dg.DrillingWindow(**profile))
    design = s.casing_design("dual_gradient", step_ft=np.int32(step))
    # At x ft below the mud line, FG = 8.55 + .0006*x, so the deep
    # mud ceiling is 8.55 + .0006*(5000 + x). At TD the floor is
    # (10.9 * 10000 - 42750) / 5000. Both limits bind.
    assert not design.window_violated
    assert design.section_mud_weights_ppg == pytest.approx([11.55, 13.25])
    # At y ft below 9000, pore + kick meets 11.55 ppg deep mud when
    # .00135*y**2 + 10.15*y - 3000 = 0.
    assert design.seat_depths_ft == pytest.approx([9284.7798603, 10000])
    mud = design.section_mud_weights_ppg[0]
    assert s.bhp_dual_gradient(6000, mud) == pytest.approx(2823.6)
    assert s.bhp_dual_gradient(5100, mud) <= .052 * 8.61 * 5100
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": geometry, "window": profile, "margins": margins, "step_ft": step,
    }}
    casing = dg.router(cfg)["dual_gradient"]["result"]["casing_design"]
    assert casing["dual_gradient"] == design.as_dict()


def test_dual_gradient_interpolated_mud_line_pore_limit():
    # At 5625 ft, pore plus kick equals 8.55 * 5000 / 5625 = 7.6 ppg.
    # The slope is -.5 / 1250. The limiting deep mud floor is
    # 7.6 - .0004 * 5625 = 5.35 ppg, higher than 5.1 ppg at TD.
    s = dg.DualGradientScreen(
        water_depth_ft=5000, air_gap_ft=625, kick_margin_ppg=.25,
        window=dg.DrillingWindow(depths_ft=[5000, 6250], pore_emw_ppg=[7.6, 7.1],
                                 fracture_emw_ppg=[10, 10]),
    )
    design = s.casing_design("dual_gradient", step_ft=1000)
    assert not design.window_violated
    assert design.section_mud_weights_ppg == pytest.approx([8.33])
    assert s._mud_line_limits()[0] == pytest.approx(5.35)


def test_mud_line_workflow_checks_inputs_before_conversion(tmp_path):
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": {"water_depth_ft": np.int32(5000)},
        "window": {"depths_ft": [5000, 5500, 10000], "pore_emw_ppg": [8, 8, 11],
                   "fracture_emw_ppg": [10, 10, 14]},
    }}
    result = dg.router(cfg)["dual_gradient"]["result"]
    assert result["mud_line_depth_ft"] == 5075
    assert not result["casing_design"]["dual_gradient"]["window_violated"]


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), np.ma.masked, math.nan, None, np.timedelta64(1, "D"),
    np.datetime64("2026-01-01"), 1j, "invalid", "8.45",
])
def test_mud_line_inputs_reject_non_real_values(bad, tmp_path):
    profile = {"depths_ft": [5000, 5500, 10000], "pore_emw_ppg": [8, 8, 11],
               "fracture_emw_ppg": [10, 10, 14]}
    s = dg.DualGradientScreen(water_depth_ft=5000, window=dg.DrillingWindow(**profile))
    with pytest.raises((TypeError, ValueError)):
        s.casing_design("dual_gradient", step_ft=bad)
    with pytest.raises((TypeError, ValueError)):
        s.casing_design(bad)
    with pytest.raises((TypeError, ValueError), match="mode"):
        s._open_hole_grid(250, bad)
    with pytest.raises((TypeError, ValueError), match="depths"):
        s._interval_feasible("dual_gradient", [bad, 6000])
    with pytest.raises((TypeError, ValueError), match="depth_ft"):
        s.mud_weight_bounds("conventional", bad)
    for override in ({"step_ft": bad}, {"geometry": {"water_depth_ft": bad}},
                     {"margins": {"kick_margin_ppg": bad}}, {"mud_weight_ppg": bad},
                     {"window": {**profile, "pore_emw_ppg": [bad, 8, 11]}}):
        settings = {"geometry": {"water_depth_ft": 5000}, "window": profile, **override}
        with pytest.raises((TypeError, ValueError)):
            dg.router({"_config_dir_path": tmp_path, "dual_gradient": settings})


def test_missing_mud_line_column(tmp_path):
    for missing in (None, [None, None], [math.nan, math.nan], np.ma.masked_all(2)):
        cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
            "geometry": {"water_depth_ft": 5000},
            "window": {"depths_ft": [5000, 10000], "pore_emw_ppg": missing,
                       "fracture_emw_ppg": [10, 14]},
        }}
        if missing is None:
            cfg["dual_gradient"]["window"].pop("pore_emw_ppg")
        with pytest.raises(ValueError, match="pore_emw_ppg"):
            dg.router(cfg)


def test_dgd_bibliography():
    # DOE/NETL GasTIPS, Summer 2005, references 5 and 6.
    assert "Smith, Gault, Witt & Weddle (SPE 71357)" in inspect.getsource(dg)


def test_friction_sign():
    calc = WellboreHydraulics(5, 4, 8.5, 12, 400, 10000, 20, 10)
    assert calc.ecd(260) == pytest.approx(12.5)
    with pytest.raises(ValueError):
        calc.ecd(-260)


def test_excess_effective_stress():
    with pytest.raises(ValueError, match="Eaton"):
        pp.eaton_pore_pressure(overburden_emw_ppg=18, normal_pressure_emw_ppg=9,
                               observed=4, normal=2)
    with pytest.raises(ValueError, match="p50"):
        pp.safe_drilling_window(pp.PorePressureDistribution(p50=-1, sigma=.5),
                                pp.PorePressureDistribution(p50=16, sigma=.5))
    # Bowers loading curve gives 10,000 psi vs 9,360 psi total.
    with pytest.raises(ValueError):
        pp.bowers_pore_pressure(overburden_emw_ppg=18, tvd_ft=10000, velocity_ft_s=14000)


@pytest.mark.parametrize("bad", [True, -1, 0])
def test_original_calibration_scalar(bad, tmp_path):
    settings = {
        "inputs": {"tvd": 10000, "overburden_emw_ppg": 18, "normal_pressure_emw_ppg": 9,
                   "eaton": {"observed": 2, "normal": 2}},
        "fracture": {"emw_ppg": 16},
        "calibration": {"measured_pore_pressure_emw_ppg": bad, "mode": "shift"},
    }
    with pytest.raises((TypeError, ValueError), match="measured"):
        pp.router({"_config_dir_path": tmp_path, "pore_pressure": settings})
    with pytest.raises((TypeError, ValueError), match="measured"):
        pp.calibrate(pp.combine_methods({"eaton": 9}), measured_emw_ppg=bad)


def test_formation_strength_guidance():
    assert "LOT/FIT" not in pp.calibrate.__doc__
    assert "formation strength" in pp.__doc__
    dist = pp.PorePressureDistribution(p50=12, sigma=.5)
    window = pp.safe_drilling_window(dist, pp.PorePressureDistribution(p50=16, sigma=0))
    assert dist.p50 == 12 and window.dynamic_feasible


def trip(**changes):
    params = dict(pipe_od=5, pipe_id=4, hole_diameter=8.5, mud_weight=12, tvd=8000,
                  plastic_viscosity=30, yield_point=10)
    return SwabSurge(**{**params, **changes})


def test_deviated_trip():
    calc = trip(md=12000)
    assert calc.evaluate(50).pressure_psi == pytest.approx(195.47, abs=.01)
    assert calc.evaluate(50).swab_emw_ppg == pytest.approx(11.530, abs=.001)
    assert calc.max_safe_trip_speed(11.65, 13).governing_ft_min == 0
    with pytest.raises(ValueError):
        trip(md=7999)


def test_turbulent_trip():
    # Lubricants 14(11), 420, eqs. 33, 38–39. Re 14032, Fanning f .007076.
    calc = trip(hole_diameter=6, mud_weight=10, plastic_viscosity=2, yield_point=0)
    assert calc.evaluate(50).pressure_psi == pytest.approx(112.92, abs=.02)
    assert calc.max_safe_trip_speed(9.9, 10.1).governing_ft_min == pytest.approx(28.13, abs=.01)


@pytest.mark.parametrize("window", [(-1, 12.35), (0, 12), (13, 12), (12, 12)])
def test_bad_trip_window(window):
    with pytest.raises(ValueError):
        trip().max_safe_trip_speed(*window)


def test_normalized_factors():
    # Bourgoyne–Young, weight reference 4 klbf/in, depth reference 10,000 ft.
    args = (8000, 34, 100, 8.5, 0, 0)
    model = rop.BourgoineYoungROP(1, 0, 0, 0, 1, 0, 0, 0)
    assert model.predict(*args).rop_ft_hr == pytest.approx(math.exp(2.303))
    model = rop.BourgoineYoungROP(1, .0001, 0, 0, 0, 0, 0, 0)
    assert model.predict(*args).rop_ft_hr == pytest.approx(math.exp(2.303 * 1.2))


def test_fitted_model_label():
    assert "fitted power law" in rop.WarrenROP.__doc__.lower()
    assert "13919" not in inspect.getsource(rop)
    assert rop.WarrenROP(2, .5, .5).predict(34, 100, 8.5).rop_ft_hr == 40


def test_missing_rop():
    with pytest.raises(ValueError):
        rop.WarrenROP(2, .5, .5).predict(math.nan, 100, 8.5)
    with pytest.raises(ValueError):
        rop.WarrenROP.fit_from_data([20, 30, 20], [90, 90, 120], [8]*3, [30, 40, math.nan])


def test_one_sided_sensitivities():
    model = rop.BourgoineYoungROP(0, 0, 0, 0, 1, 1, 0, 0)
    # Normalized weight divides both slopes by four.
    assert model.sensitivity_wob(8000, .25, 100, 8, 0, 0) == pytest.approx(1 / 32)
    assert model.sensitivity_rpm(8000, 24, 2, 8, 0, 0) == pytest.approx(24 / 3200)
    for fn in (model.sensitivity_wob, model.sensitivity_rpm):
        with pytest.raises(ValueError):
            fn(8000, 24, 2, 8, 0, 0, delta=0)


@pytest.mark.parametrize("depth", [math.nan, True, 0, -1])
def test_water_depth(depth):
    with pytest.raises((TypeError, ValueError)):
        WellDesign("standard_hole", 500).recommend_hole_type(depth, "exploration")
    with pytest.raises((TypeError, ValueError)):
        WellDesign("standard_hole", depth)


def test_min_dgd_window_is_unbounded_below_when_mud_line_head_breaks_fracture(tmp_path):
    screen = dg.DualGradientScreen(
        water_depth_ft=5000, air_gap_ft=0,
        window=dg.DrillingWindow(depths_ft=[5000, 10000], pore_emw_ppg=[8.1, 11],
                                 fracture_emw_ppg=[8.8, 14]),
    )
    # Seawater 8.55 ppg exceeds 8.8 - 0.3 = 8.5 ppg at the mud line. At 5 010 ft
    # the ceiling is (8.5104 * 5010 - 8.55 * 5000) / 10 = -11.2896 ppg and it
    # tends to -inf at the mud line, so every sampling step reports -inf.
    assert screen.available_window_ppg("dual_gradient", 5010) == pytest.approx(-11.2896)
    for step in (250, 10, np.int32(250)):
        assert screen.min_available_window_ppg("dual_gradient", step) == -math.inf
    assert screen.casing_design("dual_gradient").window_violated
    cfg = {"_config_dir_path": tmp_path, "dual_gradient": {
        "geometry": {"water_depth_ft": 5000, "air_gap_ft": 0},
        "window": {"depths_ft": [5000, 10000], "pore_emw_ppg": [8.1, 11],
                   "fracture_emw_ppg": [8.8, 14]},
    }}
    result = dg.router(cfg)["dual_gradient"]["result"]
    assert result["min_window_ppg"]["dual_gradient"] is None
    assert math.isfinite(result["min_window_ppg"]["conventional"])
