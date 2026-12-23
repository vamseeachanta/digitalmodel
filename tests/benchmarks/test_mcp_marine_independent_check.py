"""Marine MCP independent check: replay, module parity and unusual inputs.

The cases and the live capture live in benchmarks/mcp_independent_check/marine. This
test (1) replays the capture against results.csv, (2) runs each digitalmodel function
the tool is ported from on the same cases and compares it with the independent
expected values, and (3) feeds the functions NaN, zero and NumPy integer inputs,
which JSON cannot carry to the live tool.
"""

from __future__ import annotations

import importlib.util
import math
import subprocess
import sys
from pathlib import Path

import numpy as np
import pytest

MARINE = Path(__file__).resolve().parents[2] / "benchmarks" / "mcp_independent_check" / "marine"


def _load_cases():
    spec = importlib.util.spec_from_file_location("marine_independent_cases", MARINE / "cases.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


CASES_MODULE = _load_cases()
REFUSE = CASES_MODULE.REFUSE
CASES = CASES_MODULE.CASES
TF = 9.80665  # kN per tonne-force

# Module results that differ from the independent value: the finding, kept visible.
MODULE_FINDINGS = {
    ("semisub_stability", "ring_cross_pontoon_trim"):
        "#6198: flooded trim uses the transverse free-surface correction for longitudinal stability",
}


def test_replay_reproduces_results_csv():
    run = subprocess.run([sys.executable, "-B", "check.py"], cwd=MARINE, capture_output=True,
                         text=True, timeout=300)
    assert run.returncode == 0, run.stderr


def test_every_tool_has_six_or_more_cases():
    counts = {}
    for c in CASES:
        counts[c["tool"]] = counts.get(c["tool"], 0) + 1
    assert len(counts) == 14
    assert min(counts.values()) >= 6, counts


# ------------------------------------------------------------------ module adapters
def _mooring(a):
    from digitalmodel.subsea.mooring_analysis.catenary import CatenaryAnalyzer
    from digitalmodel.subsea.mooring_analysis.models import LineType, MooringLineProperties

    line = MooringLineProperties(LineType.CHAIN, a["length_m"], 100.0, 1e5,
                                 a["submerged_weight_kg_per_m"], 1e6)
    r = CatenaryAnalyzer(a["height_m"]).solve_catenary(line, a["horizontal_tension_kn"], a["height_m"])
    return dict(fairlead_tension_kn=r.fairlead_tension, arc_length_m=r.arc_length,
                horizontal_distance_m=r.horizontal_distance, grounded_length_m=r.grounded_length,
                fairlead_angle_deg=r.fairlead_angle, catenary_parameter_m=r.catenary_parameter)


def _berthing(a):
    from digitalmodel.tug.fendering import berthing_energy

    r = berthing_energy(a["displacement_t"], a["approach_speed_m_s"], a["fender_rated_energy_kj"],
                        a.get("mass_coefficient", 1.5), a.get("eccentricity_coefficient", 0.7),
                        a.get("softness_coefficient", 1.0))
    return dict(berthing_energy_kj=r.berthing_energy_kj, utilisation=r.utilisation, adequate=r.adequate)


def _bollard(a):
    from digitalmodel.tug.bollard_pull import WindPart, required_bollard_pull

    kw = {k: v for k, v in a.items() if k != "wind_parts"}
    r = required_bollard_pull(wind_parts=[WindPart(**p) for p in a["wind_parts"]], **kw)
    return dict(wind_force_tf=r.wind_t, current_force_tf=r.current_t, wave_drift_force_tf=r.wave_drift_t,
                tow_force_tf=r.tow_force_t, required_bollard_pull_tf=r.required_bp_t)


def _towline(a):
    from digitalmodel.marine_operations.towing import TowEquipment, check_towing_gear

    bp = a["continuous_bollard_pull_t"] * TF * 1000
    mbl = a.get("selected_mbl_t")
    r = check_towing_gear(TowEquipment(bp, 1.0, (mbl or 1e6) * TF * 1000, 1e12),
                          benign_area=a["towing_area"] == "benign")
    req = r.required_mbl_n / (TF * 1000)
    out = dict(required_towline_mbl_t=req, bollard_pull_factor=r.required_mbl_n / bp,
               required_bridle_leg_ulc_t=r.required_leg_ulc_n / (TF * 1000))
    if mbl is not None:
        out |= dict(towline_utilisation=req / mbl, towline_strong_enough=r.towline_ok)
    return out


def _sling(a):
    from digitalmodel.specialized.rigging.statics import calculate_two_leg_sling_forces

    r = calculate_two_leg_sling_forces(a["load_kn"], a["angle_from_vertical_deg"])
    return dict(tension_per_leg_kn=r.tension_per_leg, vertical_force_per_leg_kn=r.vertical_force_per_leg,
                left_horizontal_force_kn=r.left_horizontal_force,
                right_horizontal_force_kn=r.right_horizontal_force)


def _snapback(a):
    from digitalmodel.tug.towline import snapback_recoil_energy

    return dict(stored_energy_kj=snapback_recoil_energy(
        a["line_load_t"], a["line_length_m"], a["line_mbl_t"], a["elongation_at_break_percent"] / 100))


def _drag(a):
    from digitalmodel.current_loads.codes import dnv_cd_steady
    from digitalmodel.current_loads.loads import drag_per_metre, reynolds_number

    cd = a.get("drag_coefficient")
    if cd is None:
        cd = dnv_cd_steady(a["roughness_ratio"])
    v, d = a["current_speed_m_s"], a["diameter_m"]
    return dict(drag_n_per_m=drag_per_metre(v, d, cd, a.get("water_density_kg_m3", 1025.0)),
                drag_coefficient=cd,
                reynolds_number=reynolds_number(v, d, a.get("kinematic_viscosity_m2_s", 1.19e-6)))


def _wave(a):
    from digitalmodel.hydrodynamics.diffraction.long_wave_limits import wavenumber

    t, h = a["period_s"], a["water_depth_m"]
    k = wavenumber(2 * math.pi / t, h, a.get("gravity_m_s2", 9.80665))
    return dict(wave_number_rad_per_m=k, wavelength_m=2 * math.pi / k, phase_speed_m_s=2 * math.pi / k / t,
                kh=k * h)


def _window(a):
    from digitalmodel.weather_window.workflow import assess_weather_window

    r = assess_weather_window(a["hs_series_m"], a["hs_limit_m"], a["required_duration_hours"],
                              a["time_step_hours"], a.get("required_workability_pct"))
    return dict(workability_pct=r["workability_pct"], calm_hours_pct=r["calm_hours_pct"],
                record_hours=r["record_hours"], number_of_windows=len(r["windows"]),
                number_of_windows_long_enough=r["num_viable_windows"],
                longest_window_hours=r["longest_window_hours"],
                operation_fits_a_window=r["operation_fits_window"],
                pass_fail=r["screening_status"].upper())


def _scatter(a):
    from digitalmodel.marine_ops.installation.models import OperabilityResult
    from digitalmodel.marine_ops.installation.operability import weather_window_operability

    lim = a["limits"]
    if isinstance(lim, dict):
        tp, hs = np.asarray(lim["Tp"], float), np.asarray(lim["Hs"], float)
    elif isinstance(lim, list):
        tp, hs = np.asarray(a["Tp"], float), np.asarray(lim, float)
    else:
        tp, hs = np.array([]), np.array([])
    op = OperabilityResult(hs_limit_m=float(lim) if not isinstance(lim, (dict, list)) else 0.0,
                           tp_limits_s=hs, governing_criterion="given", operability_pct=0.0,
                           details={"tp_range_s": tp})
    return dict(operability_pct=weather_window_operability(
        op, np.asarray(a["Hs"], float), np.asarray(a["Tp"], float), np.asarray(a["counts"], float)))


def _f109(a):
    from digitalmodel.subsea.on_bottom_stability.dnv_rp_f109 import absolute_stability_margin

    r = absolute_stability_margin(a["submerged_weight_n_per_m"], a["horizontal_peak_n_per_m"],
                                  a["lift_peak_n_per_m"], a["mu_soil"], a["gamma_sc"],
                                  F_R_N_m=a.get("passive_resistance_n_per_m", 0.0),
                                  passive_resistance_basis=a.get("passive_resistance_basis"))
    return dict(required_weight_n_per_m=r.required_weight_N_m, weight_margin_n_per_m=r.weight_margin_N_m,
                weight_margin_ratio=r.weight_margin_ratio, governing_check=r.governing_check,
                is_stable=r.is_stable, lateral_utilisation=r.lateral_utilisation,
                vertical_utilisation=r.vertical_utilisation)


def _slosh(a):
    from digitalmodel.hydrodynamics.sloshing import api650_convective_period

    return dict(convective_period_s=api650_convective_period(a["tank_diameter_m"], a["liquid_height_m"]))


def _heave(a):
    from digitalmodel.naval_architecture.semisub_heave import HeaveInput, heave_screen

    data = {k: v for k, v in a.items() if k != "members"}
    data["members"] = [dict(m, name=f"member {i}") for i, m in enumerate(a["members"])]
    r = heave_screen(HeaveInput.from_dict(data), periods_s=range(5, 31))
    out = dict(waterplane_area_m2=r.waterplane_area_m2, stiffness_kn_m=r.stiffness_kn_m,
               natural_period_s=r.natural_period_s, cancellation_period_s=r.cancellation_period_s,
               added_mass_t=r.added_mass_t)
    out |= {f"rao_table.{i}.rao_m_m": x for i, x in enumerate(r.rao_m_m)}
    return out


def _box(name, b, key, default):
    return {"name": name, "x_m": b["box_m"][0:2], "y_m": b["box_m"][2:4], "z_m": b["box_m"][4:6],
            key: b.get(key, default)}


def _semi(a):
    from digitalmodel.naval_architecture.semisub_stability import SemiInput, semisub_stability

    lc, bc, sl, st, top = a["columns_m"]
    wp, hp = a["pontoon_m"]
    r = semisub_stability(SemiInput.from_dict(dict(
        pontoon=a["pontoon"], column_length_m=lc, column_width_m=bc, column_spacing_long_m=sl,
        column_spacing_trans_m=st, column_top_m=top, pontoon_width_m=wp, pontoon_height_m=hp,
        draft_m=a["draft_m"], weight_t=a["weight_t"], kg_m=a["kg_m"], lcg_m=a.get("lcg_m", 0.0),
        tanks=[_box(f"tank {i}", t, "usable_fraction", 1.0) for i, t in enumerate(a.get("tanks", []))],
        compartments=[_box(f"compartment {i}", c, "permeability", 0.95)
                      for i, c in enumerate(a.get("compartments", []))])))
    out = {f"intact.{k}": getattr(r, k) for k in (
        "displacement_t", "volume_m3", "waterplane_area_m2", "kb_m", "bm_trans_m", "bm_long_m", "kg_m",
        "free_surface_correction_m", "free_surface_correction_long_m", "gm_trans_m", "gm_long_m")}
    out |= {f"ballast.{k}": getattr(r.ballast, k) for k in (
        "required_t", "usable_t", "usable_with_one_unavailable_t", "margin_with_one_unavailable_t",
        "fill_fraction", "sufficient_with_one_unavailable", "ballast_kg_m")}
    for i, f in enumerate(r.flooded):
        out |= {f"flooded.{i}.{k}": getattr(f, k) for k in (
            "draft_m", "flooded_volume_m3", "equilibrium_heel_deg", "gm_damaged_m",
            "small_angle_heel_deg", "trim_by_stern_m")}
    return out


ADAPTERS = dict(mooring_catenary=_mooring, berthing_energy=_berthing, bollard_pull_required=_bollard,
                towline_load=_towline, sling_tension=_sling, snapback_energy=_snapback,
                current_drag=_drag, wave_number=_wave, weather_window=_window,
                scatter_workability=_scatter, stability_weight=_f109, tank_sloshing_period=_slosh,
                semisub_heave=_heave, semisub_stability=_semi)

NUMERIC = [c for c in CASES if c["expected"] != REFUSE and set(c["expected"]) - {"warning"}]


def _close(expected, actual, rel):
    if expected is None or isinstance(expected, (bool, str)):
        return actual == expected and type(actual) is type(expected)
    # Python returns -0.0 for the trim of a centred compartment; compare as numbers.
    return math.isclose(float(actual), expected, rel_tol=rel, abs_tol=1e-9)


@pytest.mark.parametrize("c", NUMERIC, ids=[f"{c['tool']}-{c['case']}" for c in NUMERIC])
def test_module_matches_independent_value(c):
    if (c["tool"], c["case"]) in MODULE_FINDINGS:
        pytest.xfail(MODULE_FINDINGS[c["tool"], c["case"]])
    got = ADAPTERS[c["tool"]](c["args"])
    checked = 0
    for field, expected in c["expected"].items():
        if field not in got:  # warnings, labels and port-only fields
            continue
        checked += 1
        assert _close(expected, got[field], max(c["rel"], 1e-9)), (field, expected, got[field])
    assert checked, "no field of this case is reachable through the module"


def test_trim_finding_reproduces_in_module():
    """The module's damaged trim equals the value computed with the transverse correction."""
    c = next(x for x in CASES if x["case"] == "ring_cross_pontoon_trim")
    got = _semi(c["args"])["flooded.0.trim_by_stern_m"]
    assert got == pytest.approx(-12.263051216, rel=1e-6)
    assert c["expected"]["flooded.0.trim_by_stern_m"] == pytest.approx(-13.459591822, rel=1e-6)


# ------------------------------------------------------------------ unusual inputs
NAN = float("nan")


@pytest.mark.parametrize("call", [
    lambda: _berthing(dict(displacement_t=NAN, approach_speed_m_s=0.1, fender_rated_energy_kj=10)),
    lambda: _bollard(dict(wind_parts=[], wind_speed_m_s=NAN, current_speed_m_s=1, bow_area_m2=1,
                          drag_coefficient=1, beam_m=1, hs_m=0, reflection_coefficient=0.5,
                          tug_efficiency=1)),
    lambda: _sling(dict(load_kn=NAN, angle_from_vertical_deg=30)),
    lambda: _sling(dict(load_kn=10, angle_from_vertical_deg=NAN)),
    lambda: _wave(dict(period_s=NAN, water_depth_m=10)),
    lambda: _wave(dict(period_s=10, water_depth_m=NAN)),
    lambda: _f109(dict(submerged_weight_n_per_m=NAN, horizontal_peak_n_per_m=1, lift_peak_n_per_m=1,
                       mu_soil=0.5, gamma_sc=1.1)),
    lambda: _mooring(dict(horizontal_tension_kn=NAN, height_m=100, length_m=900,
                          submerged_weight_kg_per_m=100)),
    lambda: _drag(dict(current_speed_m_s=1.0, diameter_m=1.0, roughness_ratio=NAN)),
    lambda: _window(dict(hs_series_m=[1.0, 1.0], time_step_hours=NAN, hs_limit_m=2.0,
                         required_duration_hours=1.0)),
])
def test_nan_is_refused(call):
    with pytest.raises(ValueError):
        call()


def test_zero_inputs():
    zero_speed = _berthing(dict(displacement_t=5000, approach_speed_m_s=0, fender_rated_energy_kj=10))
    assert zero_speed["berthing_energy_kj"] == 0 and zero_speed["adequate"] is True
    assert _drag(dict(current_speed_m_s=0.0, diameter_m=1.0, drag_coefficient=1.0))["drag_n_per_m"] == 0
    assert _sling(dict(load_kn=10, angle_from_vertical_deg=0))["right_horizontal_force_kn"] == 0
    for call in (lambda: _sling(dict(load_kn=0, angle_from_vertical_deg=30)),
                 lambda: _wave(dict(period_s=10, water_depth_m=0)),
                 lambda: _slosh(dict(tank_diameter_m=30, liquid_height_m=0))):
        with pytest.raises(ValueError):
            call()


@pytest.mark.parametrize("c", [c for c in NUMERIC if c["tool"] in (
    "berthing_energy", "sling_tension", "snapback_energy", "tank_sloshing_period", "wave_number",
    "stability_weight", "towline_load", "current_drag")], ids=lambda c: f"{c['tool']}-{c['case']}")
def test_numpy_integer_inputs_match_float(c):
    """Integer-valued inputs given as np.int64 give the same answer as the floats."""
    args = {k: (np.int64(v) if isinstance(v, (int, float)) and not isinstance(v, bool)
                and float(v).is_integer() else v) for k, v in c["args"].items()}
    assert ADAPTERS[c["tool"]](args) == pytest.approx(ADAPTERS[c["tool"]](c["args"]), rel=1e-15)
