"""Marine MCP independent check: replay, module parity and unusual inputs.

The cases and the live capture live in benchmarks/mcp_independent_check/marine. This
test (1) replays the capture against results.csv, (2) runs each digitalmodel function
the tool is ported from on the same cases and compares it with the independent
expected values, and (3) feeds the functions NaN and NumPy integer inputs, which JSON
cannot carry to the live tool, and zero inputs.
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

# Fields the port adds that the ported module function does not return. Every other expected
# field must come back from the module.
PORT_ONLY = {
    "snapback_energy": {"line_stretch_m", "load_to_mbl_ratio"},
    "wave_number": {"deep_water_wavelength_m", "depth_regime"},
    "tank_sloshing_period": {"liquid_height_to_diameter", "sloshing_period_coefficient_ks"},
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
    if mbl is None:
        out |= dict(towline_utilisation=None, towline_strong_enough=None)
    else:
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

    # marine.cases.snap starts with unloaded length. The Python API takes
    # stretched length at the applied load, with strain proportional to load.
    strain_at_break = a["elongation_at_break_percent"] / 100
    strain = strain_at_break * a["line_load_t"] / a["line_mbl_t"]
    stretched = a["line_length_m"] * (1 + strain)
    return dict(stored_energy_kj=snapback_recoil_energy(
        a["line_load_t"], stretched, a["line_mbl_t"], strain_at_break))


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
    # A boolean is not a number here, though Python treats True as 1.
    if isinstance(actual, (bool, np.bool_)) or not isinstance(actual, (int, float, np.integer, np.floating)):
        return False
    # Python returns -0.0 for the trim of a centred compartment; compare as numbers. The limit is
    # relative to a nonzero reference; only a zero reference takes the absolute ZERO_ABS.
    try:
        actual = float(actual)
    except OverflowError:
        return False
    if not math.isfinite(actual):
        return False
    if expected == 0:
        return abs(actual) <= CASES_MODULE.ZERO_ABS
    return abs(actual - expected) <= rel * abs(expected)


def _parity_problems(c, got):
    """(field, expected, module value) for every expected field the module misses or gets wrong."""
    skip = {"warning"} | PORT_ONLY.get(c["tool"], set())
    out = []
    for field, expected in c["expected"].items():
        if field in skip:
            continue
        actual = got.get(field, "absent")
        if not _close(expected, actual, c["rel"]):
            out.append((field, expected, actual))
    return out


@pytest.mark.parametrize("c", NUMERIC, ids=[f"{c['tool']}-{c['case']}" for c in NUMERIC])
def test_module_matches_independent_value(c):
    args = c["args"]
    if (c["tool"], c["case"]) == ("scatter_workability", "curve_ends_held"):
        # The archived tool extended [7, 9] s to [6, 10] s. The module now
        # requires evidence at both outer bins. Check refusal first, then
        # replay the captured assumption with explicit 3 m and 1 m limits.
        with pytest.raises(ValueError, match="outside assessed period range"):
            _scatter(args)
        args = dict(args, limits={"Tp": [6, 7, 9, 10], "Hs": [3, 3, 1, 1]})
    assert _parity_problems(c, ADAPTERS[c["tool"]](args)) == []


def test_parity_rejects_missing_fields_and_booleans():
    """A missing flooded result, an absent field or a boolean for a number is a failure."""
    c = next(x for x in CASES if x["case"] == "ring_side_compartment")
    got = _semi(c["args"])
    assert _parity_problems(c, got) == []
    intact_only = {k: v for k, v in got.items() if not k.startswith("flooded.")}
    flooded = [f for f in c["expected"] if f.startswith("flooded.")]
    assert flooded and {p[0] for p in _parity_problems(c, intact_only)} == set(flooded)
    eq = next(x for x in CASES if x["tool"] == "berthing_energy" and x["case"] == "equality")
    assert eq["expected"]["utilisation"] == pytest.approx(1.0)
    assert not _close(eq["expected"]["utilisation"], True, 1e-9)
    assert not _close(1.0, np.True_, 1e-9)
    assert not _close(1.0, NAN_VALUE, 1e-9)
    assert _close(1.0, np.float64(1.0), 1e-9) and _close(3.0, np.int32(3), 1e-9)


NAN_VALUE = float("nan")


def test_flooded_trim_matches_longitudinal_correction():
    """#6491 fixed the module after the capture, which still shows #6198."""
    c = next(x for x in CASES if x["case"] == "ring_cross_pontoon_trim")
    got = _semi(c["args"])["flooded.0.trim_by_stern_m"]
    saved = _capture()[c["tool"]][c["case"]]["result"]["flooded"][0]
    assert saved["trim_by_stern_m"] == pytest.approx(-12.263051216, rel=1e-6)
    assert got == pytest.approx(-13.459591822, rel=1e-6)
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
@pytest.mark.parametrize("np_int", [np.int32, np.int64])
def test_numpy_integer_inputs_match_float(c, np_int):
    """Integer-valued inputs given as NumPy integers give the same answer as the floats."""
    args = {k: (np_int(v) if isinstance(v, (int, float)) and not isinstance(v, bool)
                and float(v).is_integer() else v) for k, v in c["args"].items()}
    assert ADAPTERS[c["tool"]](args) == pytest.approx(ADAPTERS[c["tool"]](c["args"]), rel=1e-15)


# ------------------------------------------------------------------ the replay checker
def _load_check():
    sys.path.insert(0, str(MARINE))
    try:
        spec = importlib.util.spec_from_file_location("marine_independent_check", MARINE / "check.py")
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
    finally:
        sys.path.remove(str(MARINE))
    return module


CHECK = _load_check()


def _capture():
    import json

    return json.loads(CHECK.CAPTURE.read_text(encoding="utf-8"))


def test_snapback_fixture_uses_unloaded_length():
    case = next(c for c in CASES if (c["tool"], c["case"]) == ("snapback_energy", "at_mbl"))
    captured = _capture()["snapback_energy"]["at_mbl"]
    assert case["args"] == captured["args"] == dict(
        line_length_m=100, line_load_t=100, line_mbl_t=100, elongation_at_break_percent=20,
    )
    # At break, 20% of 100 m unloaded adds 20 m. The API takes 120 m stretched.
    energy = 0.5 * 100 * TF * 20
    for result in (case["expected"], captured["result"]):
        assert result["line_stretch_m"] == 20
        assert result["stored_energy_kj"] == pytest.approx(energy)
    assert _snapback(case["args"])["stored_energy_kj"] == pytest.approx(energy)


def _row(cap, tool, name, field=None):
    return next(r for r in CHECK.rows(cap) if r[0] == tool and r[1] == name and field in (None, r[3]))


@pytest.mark.parametrize("error", [
    "HTTP 503",
    'JSON-RPC {"code": -32603, "message": "Internal error"}',
    "tool not listed",
    "Input refused. load_kn: must be greater than 0.",  # refuses, but not the input under test
    "",
    None,
])
def test_infrastructure_error_or_wrong_input_is_not_a_refusal(error):
    cap = _capture()
    item = cap["sling_tension"]["horizontal_refused"]
    assert _row(cap, "sling_tension", "horizontal_refused")[-1] == "pass"
    if error is None:
        del item["error"]
        item["result"] = {}
    else:
        item["error"] = error
    assert _row(cap, "sling_tension", "horizontal_refused")[-1] == "FAIL"


def test_every_saved_refusal_names_its_input():
    rows = [r for r in CHECK.rows(_capture()) if r[3] == "refusal"]
    assert len(rows) == 10 and all(r[-1] == "pass" for r in rows)


@pytest.mark.parametrize("reply", [
    CHECK.Infrastructure("HTTP 503: unavailable"),
    CHECK.Infrastructure('JSON-RPC {"code": -32603}'),
])
def test_live_collect_aborts_on_infrastructure_error(monkeypatch, reply):
    tools = {c["tool"] for c in CASES}

    def rpc(url, request_id, method, params):
        if method == "tools/list":
            return {"tools": [{"name": t} for t in tools]}
        raise reply

    monkeypatch.setattr(CHECK, "rpc", rpc)
    with pytest.raises(SystemExit, match="aborted"):
        CHECK.collect("http://unused.invalid")


def test_live_collect_aborts_when_a_tool_is_not_listed(monkeypatch):
    monkeypatch.setattr(CHECK, "rpc", lambda *a: {"tools": [{"name": "berthing_energy"}]})
    with pytest.raises(SystemExit, match="not listed"):
        CHECK.collect("http://unused.invalid")


def test_heave_cases_check_the_whole_table():
    """Every heave case checks the tool's full table, 5 to 30 s, against the capture."""
    cap = _capture()
    for c in CASES:
        if c["tool"] != "semisub_heave" or c["expected"] == REFUSE:
            continue
        returned = cap["semisub_heave"][c["case"]]["result"]["rao_table"]
        assert [r["period_s"] for r in returned] == list(range(5, 31))
        assert {f"rao_table.{i}.rao_m_m" for i in range(26)} <= set(c["expected"]), c["case"]


def test_port_heave_error_is_the_added_mass_depth_factor():
    """The ring cases fail at 27-30 s; with cosh in place of sinh in the a33 term the
    reference reproduces the port to 1e-12, so that is the port's error."""
    cap = _capture()
    for name in ("four_column_ring", "undamped_resonance_band"):
        failed = [int(r[3].split(".")[1]) + 5 for r in CHECK.rows(cap)
                  if r[1] == name and r[-1] == "FAIL"]
        assert failed == [27, 28, 29, 30], name
        a = cap["semisub_heave"][name]["args"]
        original = CASES_MODULE.depth_v
        try:
            CASES_MODULE.depth_v = CASES_MODULE.depth_p
            _, as_port = CASES_MODULE.heave(a["members"], a["mass_t"], a["added_mass_t"],
                                            a.get("damping_kn_s_m"), a["water_depth_m"])
        finally:
            CASES_MODULE.depth_v = original
        for i, row in enumerate(cap["semisub_heave"][name]["result"]["rao_table"]):
            if row["rao_m_m"] is not None:
                assert row["rao_m_m"] == pytest.approx(as_port[f"rao_table.{i}.rao_m_m"], rel=1e-12)


@pytest.mark.parametrize("bad", ["nan", "absent", "bool", "string"])
def test_bad_returned_number_fails(bad):
    cap = _capture()
    result = cap["berthing_energy"]["tanker_typical"]["result"]
    if bad == "absent":
        del result["berthing_energy_kj"]
    else:
        result["berthing_energy_kj"] = dict(nan=float("nan"), bool=True, string="1")[bad]
    assert _row(cap, "berthing_energy", "tanker_typical", "berthing_energy_kj")[-1] == "FAIL"


def test_last_bit_differences_print_as_zero():
    """The replay table must not depend on the platform's libm (CI differed in the 16th digit)."""
    assert CHECK.compare(2644.716482, 2644.716482 * (1 + 3.4e-16), 1e-9) == ("0", True)
    assert CHECK.compare(-250.0, -250.0 * (1 - 2.3e-16), 1e-9) == ("0", True)
    assert CHECK.compare(0.0, 0.0, 1e-9) == ("0", True)
    assert CHECK.compare(1.0, 1.0 + 2e-12, 1e-9)[0] == "2e-12"


@pytest.mark.parametrize("factor", [1.000001, 1.001, 1 - 1e-6])
def test_small_nonzero_reference_uses_relative_tolerance(factor):
    """Round 2, point 1: snapback tiny_load stores 4.903325e-7 kJ, so an absolute allowance of
    1e-12 (replay) or 1e-9 (parity) is 2000 to 2e6 times its 1e-9 relative limit. Both checks
    must reject 1e-6 and 1e-3 relative errors."""
    tool, name, field = "snapback_energy", "tiny_load", "stored_energy_kj"
    c = next(x for x in CASES if (x["tool"], x["case"]) == (tool, name))
    assert c["rel"] == 1e-9 and c["expected"][field] == pytest.approx(0.5 * 0.001 * TF * 1e-4,
                                                                      rel=1e-12)
    y = c["expected"][field] * factor
    cap = _capture()
    cap[tool][name]["result"][field] = y
    assert _row(cap, tool, name, field)[-1] == "FAIL"
    assert [p[0] for p in _parity_problems(c, {field: y})] == [field]


def test_zero_reference_uses_the_stated_absolute_tolerance():
    """A zero reference has no relative scale: ZERO_ABS applies there, and only there."""
    zero_abs = CASES_MODULE.ZERO_ABS
    assert CHECK.compare(0.0, 0.5 * zero_abs, 1e-9)[1] and _close(0.0, -0.5 * zero_abs, 1e-9)
    assert not CHECK.compare(0.0, 2 * zero_abs, 1e-9)[1] and not _close(0.0, 2 * zero_abs, 1e-9)
    assert CHECK.compare(0.0, -0.0, 1e-9) == ("0", True) and _close(0.0, np.int32(0), 1e-9)
    # A nonzero reference gets no absolute allowance at all, however small it is.
    assert not CHECK.compare(1e-15, 2e-15, 1e-9)[1] and not _close(1e-15, 2e-15, 1e-9)
    assert CHECK.compare(1e-15, 1e-15 * (1 + 5e-10), 1e-9)[1]
    assert _close(1e-15, 1e-15 * (1 + 5e-10), 1e-9)


def test_references_do_not_depend_on_the_python_sum_algorithm(monkeypatch):
    """Python 3.12 made float sum() compensated (gh-100425); 3.11, also supported, adds left
    to right. Rebuild the cases with a plain left-to-right sum: every reference must be the
    same, and the pressed-full case must still have fill 1 and no free surface."""
    import builtins
    import functools
    import operator

    def naive_sum(values, start=0):
        return functools.reduce(operator.add, values, start)

    monkeypatch.setattr(builtins, "sum", naive_sum)
    rebuilt = {(c["tool"], c["case"]): c for c in _load_cases().CASES}
    full = rebuilt[("semisub_stability", "tanks_pressed_full")]
    assert full["expected"]["ballast.fill_fraction"] == 1.0
    assert full["expected"]["intact.free_surface_correction_m"] == 0.0
    assert full["expected"]["intact.free_surface_correction_long_m"] == 0.0
    for c in CASES:
        other = rebuilt[(c["tool"], c["case"])]
        assert other["args"] == c["args"], c["case"]
        if c["expected"] is REFUSE:
            continue
        for key, want in c["expected"].items():
            assert _close(want, other["expected"][key], 1e-12), (c["case"], key)


def test_refusal_requires_whole_input_name():
    assert not CHECK.refused_as_intended("Input refused. other_length_m", ("length_m",))


def test_capture_arguments_distinguish_false_from_zero():
    cap = _capture()
    cap["sling_tension"]["vertical_legs"]["args"]["angle_from_vertical_deg"] = False
    with pytest.raises(SystemExit, match="stale"):
        CHECK.rows(cap)


@pytest.mark.parametrize("bad", [NAN, None, True, "0", [], -1, 100, 10**400])
def test_zero_occurrences_need_zero_workability_and_warning(bad):
    cap = _capture()
    tool, name = "scatter_workability", "all_zero_counts"
    cap[tool][name]["result"]["operability_pct"] = bad
    assert (tool, name) in CHECK.summary(cap)[-1]


@pytest.mark.parametrize("change", ["period", "extra"])
def test_heave_replay_rejects_invalid_period_grid(change):
    cap = _capture()
    tool, name = "semisub_heave", "single_column_deep"
    table = cap[tool][name]["result"]["rao_table"]
    if change == "period":
        table[0]["period_s"] = 0
    else:
        table.append(table[-1])
    assert (tool, name) in CHECK.summary(cap)[-1]


def test_ballast_residual_reports_the_limit_used():
    row = _row(_capture(), "semisub_stability", "twin_weight_equals_displacement",
               "ballast.required_t")
    assert float(row[7]) == CASES_MODULE.ZERO_ABS < abs(float(row[6]))
    assert row[-1] == "FAIL"


def test_oversized_integer_fails_both_comparisons():
    assert not _close(1, 10**400, 1e-9)
    assert not CHECK.compare(1, 10**400, 1e-9)[1]


def test_heave_series_rejects_nonfinite_or_unbounded_arguments():
    for x in (1e308, NAN, math.inf):
        with pytest.raises(ValueError):
            CASES_MODULE.j1(x)


def test_horizontal_sling_has_no_finite_reference_tension():
    with pytest.raises(ValueError):
        CASES_MODULE.sling(200, 90)
