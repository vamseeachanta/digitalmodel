"""Riser frame J0: hand-checked static rows, refusals, parity with the present modules, drift."""
from __future__ import annotations

import json
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.riser_frame import inventory, load_cases, runner
from digitalmodel.riser_frame.result_table import ADAPTER_FIELDS, FIELDS, NOT_COMPUTED, make_row

ROOT = Path(__file__).resolve().parents[2]
WORKED = ROOT / "docs/domains/risers/worked-configurations"
G = 9.80665
CF_OPERATING = "api-rp-2rd.design-case-factor.operating"


@pytest.fixture(scope="module")
def rows():
    return runner.run()


def one(rows, kind, case, station):
    (row,) = [r for r in rows if r.riser_type == kind and r.load_case == case and r.station == station]
    return row


def committed(name):
    return json.loads((WORKED / name).read_text(encoding="utf-8"))


# --- every type runs and gives at least the static row --------------------------------------------
def test_all_ten_types_give_an_operating_static_row(rows):
    assert len(runner.TYPE_IDS) == 10
    for kind in runner.TYPE_IDS:
        operating = [r for r in rows if r.riser_type == kind and r.load_case == "operating"]
        assert operating and any("tension_n" in r.values for r in operating), kind


def test_a_gap_is_never_zero_and_never_a_pass(rows):
    for r in rows:
        assert set(r.values).isdisjoint(r.reasons), (r.riser_type, r.station)
        assert set(r.values) | set(r.reasons) == set(FIELDS)
        assert all(r.reasons[f].strip() for f in r.reasons)
        # no fatigue is computed at J0, so no row may pass overall
        assert r.status != "pass"
        if "combined_utilisation" not in r.values:
            assert r.static_status == NOT_COMPUTED and r.governing_limit == NOT_COMPUTED


def test_without_a_factor_value_the_utilisation_is_not_computed(rows):
    for r in rows:
        assert "von_mises_utilisation" not in r.values
    hook = one(rows, "completion_workover", "operating", "hook")
    assert CF_OPERATING in hook.reasons["von_mises_utilisation"]


# --- hand-checked static rows ---------------------------------------------------------------------
def test_hand_check_landing_string_hook_row():
    """2000 m uniform string, 250 kN effective payload, 50 kN overpull, equal fluid inside and out."""
    od, t, fy, p = 0.168275, 0.016, 550e6, 10e6
    di = od - 2 * t
    area = math.pi / 4 * (od**2 - di**2)
    tension = 250e3 + 50e3 + area * (7850 - 1050) * 9.81 * 2000
    true = tension + p * math.pi / 4 * di**2
    s_a, s_h, s_r = true / area, p * od / (2 * t) - p, -p * di / (od + di)
    vm = math.sqrt(((s_a - s_h) ** 2 + (s_h - s_r) ** 2 + (s_r - s_a) ** 2) / 2)
    row = one(runner.run(["completion_workover"], ["operating"], factors={CF_OPERATING: 1.0}),
              "completion_workover", "operating", "hook")
    assert row.values["tension_n"] == pytest.approx(tension, rel=1e-9)
    assert row.values["von_mises_pa"] == pytest.approx(vm, rel=1e-9)
    assert row.values["von_mises_utilisation"] == pytest.approx(vm / (2 / 3 * fy), rel=1e-9)
    assert row.static_status == "pass" and row.governing_limit == "von_mises"
    assert "bending" in row.reasons["bending_moment_nm"]


def test_hand_check_hybrid_tower_rows(rows):
    """Can uplift, tower weight and drag of hybrid-slor-1500m by hand; jumper forces from the module record."""
    uplift = (1025 * math.pi * 2.3**2 * 20 - 90000) * G
    weight = 930 * 1360
    drag = 0.5 * 1025 * 0.4**2 * 1.1 * 0.32 * 1360  # configuration current (operating case)
    jumper = committed("free-standing-riser-results.json")["cases"][0]["states"]["intact"]["metrics"]
    h, v = jumper["jumper_horizontal_n"]["value"], jumper["jumper_downward_n"]["value"]
    top = one(rows, "hybrid_tower_slor", "operating", "gooseneck")
    base = one(rows, "hybrid_tower_slor", "operating", "base")
    assert top.values["tension_n"] == pytest.approx(uplift - v, rel=1e-9)
    assert base.values["tension_n"] == pytest.approx(uplift - v - weight, rel=1e-9)
    assert top.values["angle_deg"] == pytest.approx(math.degrees(math.atan2(h + drag / 2, uplift - v - weight / 2)),
                                                    rel=1e-9)
    assert one(rows, "hybrid_tower_slor", "operating", "buoyancy can").values["clearance_m"] == pytest.approx(
        1500 - 1360 - 20)


def test_hand_check_cable_hang_off_row(rows):
    """Inextensible catenary with horizontal touchdown: T = H + w d, angle from vertical atan(H / (w s))."""
    from digitalmodel.subsea.umbilicals.cable_cases import dynamic_cable_sets

    mass = next(s for s in dynamic_cable_sets() if s["conductor_mm2"] == 150)["mass_in_seawater_kg_m"]
    w, h, d = mass * G, 20000.0, 200.0
    s = math.sqrt(d * d + 2 * (h / w) * d)
    row = one(rows, "umbilical_cable", "operating", "hang-off")
    assert row.values["tension_n"] == pytest.approx(h + w * d, rel=1e-9)
    assert row.values["angle_deg"] == pytest.approx(math.degrees(math.atan(h / (w * s))), rel=1e-9)
    assert row.checks["working_load"] == pytest.approx((h + w * d) / 125000.0, rel=1e-9)


# --- same numbers as the present modules ----------------------------------------------------------
def test_drilling_matches_committed_results(rows):
    ref = committed("drilling-riser-1524m-results.json")["base"]["static_response"][-1]["varying_tension"]
    upper, lower = one(rows, "drilling", "operating", "upper flex joint"), one(rows, "drilling", "operating",
                                                                                 "lower flex joint")
    assert upper.values["tension_n"] / 1e3 == pytest.approx(ref["top_tension_kn"], rel=1e-5)
    assert lower.values["tension_n"] / 1e3 == pytest.approx(ref["bottom_tension_kn"], rel=1e-5)
    assert lower.values["angle_deg"] == pytest.approx(ref["angle_lower_deg"], rel=1e-5)
    assert upper.values["angle_deg"] == pytest.approx(abs(ref["angle_upper_deg"]), rel=1e-5)
    peak = one(rows, "drilling", "operating", "peak moment")
    assert peak.values["bending_moment_nm"] / 1e3 == pytest.approx(ref["max_moment_knm"], rel=1e-5)


def test_landing_string_ttr_and_flexible_match_committed_results(rows):
    hook = committed("landing-string-results.json")[1]["trials"][1]
    assert one(rows, "completion_workover", "operating", "hook").values["tension_n"] == pytest.approx(
        hook["hook_load_n"], rel=1e-9)
    ttr = committed("ttr-results.json")[1]["base"]
    assert one(rows, "ttr", "operating", "top").values["tension_n"] == pytest.approx(ttr["top_N"], rel=1e-9)
    wellhead = one(rows, "ttr", "operating", "wellhead")
    assert wellhead.values["tension_n"] == pytest.approx(ttr["base_N"], rel=1e-9)
    assert math.radians(wellhead.values["angle_deg"]) == pytest.approx(abs(ttr["lower_rad"]), rel=1e-6)
    flex = next(c for c in committed("flexible-results.json") if c["inputs"]["form"] == "free")["trials"][0]
    assert one(rows, "flexible", "operating", "hang-off").values["tension_n"] == pytest.approx(flex["top_n"],
                                                                                               rel=1e-5)
    touchdown = one(rows, "flexible", "operating", "touchdown")
    assert touchdown.values["tension_n"] == pytest.approx(flex["touchdown_n"], rel=1e-5)
    assert touchdown.checks["bend_radius"] == pytest.approx(6 / flex["radius_m"], rel=1e-5)


@pytest.mark.parametrize("kind, case_id", [("scr", "scr-1500m-10in"), ("slwr", "slwr-2000m-10in")])
def test_catenary_screens_match_committed_results(rows, kind, case_id):
    case = next(c for c in committed("scr-slwr-results.json")["cases"] if c["case_id"] == case_id)
    ref = case["offset_results"][case["zero_offset_index"]]
    assert one(rows, kind, "operating", "hang-off").values["tension_n"] == pytest.approx(ref["top_tension_n"],
                                                                                        rel=1e-5)
    assert one(rows, kind, "operating", "touchdown").values["tension_n"] == pytest.approx(
        ref["touchdown_effective_tension_n"], rel=1e-5)
    line = one(rows, kind, "operating", "line maximum")
    # The frame uses the API RP 2RD three-term stress, about 3 % above the screen's thin-wall two-term value.
    assert line.values["von_mises_pa"] > 448e6 * ref["static_von_mises_utilisation"] * 1.03


def test_tower_buoy_and_jumper_match_committed_results(rows):
    metrics = committed("free-standing-riser-results.json")["cases"][0]["states"]
    intact, damaged = metrics["intact"]["metrics"], metrics["damaged"]["metrics"]
    assert one(rows, "hybrid_tower_slor", "operating", "gooseneck").values["tension_n"] == pytest.approx(
        intact["top_tension_n"]["value"], rel=1e-9)
    # accidental: one compartment flooded, configuration current
    assert one(rows, "hybrid_tower_slor", "accidental", "gooseneck").values["tension_n"] == pytest.approx(
        damaged["top_tension_n"]["value"], rel=1e-9)
    h, v = intact["jumper_horizontal_n"]["value"], intact["jumper_downward_n"]["value"]
    assert one(rows, "jumper", "operating", "tower end").values["tension_n"] == pytest.approx(math.hypot(h, v),
                                                                                             rel=1e-9)
    trials = committed("bsr-results.json")[0]["trials"]
    for case, removed in (("operating", 0), ("accidental", 1)):
        ref = next(t for t in trials if t["removed"] == removed and t["uplift_factor"] == 1.0)
        tether = one(rows, "buoyancy_supported", case, "tether")
        assert tether.values["tension_n"] == pytest.approx(ref["tension_n"], rel=1e-5)
        assert tether.values["angle_deg"] == pytest.approx(ref["inclination_deg"], rel=1e-5)
        assert one(rows, "buoyancy_supported", case, "SCR at buoy").values["tension_n"] == pytest.approx(
            ref["scr_n"], rel=1e-5)


# --- review round 2: no result for loads not applied; solver validity; API stress basis --------------
FACTORS = {f"api-rp-2rd.design-case-factor.{c}": f for c, f in
           (("operating", 1.0), ("extreme", 1.2), ("survival", 1.5), ("accidental", 1.5))}  # test inputs only


@pytest.fixture(scope="module")
def factored():
    return runner.run(factors=FACTORS)


@pytest.mark.parametrize("kind", ["completion_workover", "ttr", "scr", "slwr", "flexible", "buoyancy_supported",
                                  "umbilical_cable", "jumper"])
@pytest.mark.parametrize("case", ["extreme", "survival"])
def test_a_case_whose_current_is_not_applied_gives_a_gap_row(factored, kind, case):
    (row,) = [r for r in factored if r.riser_type == kind and r.load_case == case]
    assert row.station == "all" and row.static_status == NOT_COMPUTED
    assert "von_mises_utilisation" not in row.values and "tension_n" not in row.values
    assert f"does not apply the {case} environment" in row.reasons["von_mises_utilisation"]


def test_only_solvers_that_take_the_current_give_extreme_and_survival_results(factored):
    for r in factored:
        if r.load_case in ("extreme", "survival") and r.station != "all":
            assert r.riser_type in ("drilling", "hybrid_tower_slor") and r.environment_applied


def test_unapplied_environment_reason_refuses_a_bad_current():
    kind = runner.TYPES[runner.TYPE_IDS.index("ttr")]
    base = load_cases.sea_state("extreme", "gom-west-central-deepwater")
    from dataclasses import replace

    assert "1.91 m/s" in runner.environment_not_applied(kind, base)
    for bad in (float("nan"), -1.0, True):
        with pytest.raises((ValueError, TypeError)):
            runner.environment_not_applied(kind, replace(base, current_m_s=bad))


@pytest.mark.parametrize("case", ["extreme", "survival"])
def test_drilling_beyond_the_small_angle_limit_gives_tension_only(factored, case):
    from digitalmodel.drilling_riser.riser_response import SMALL_ANGLE_LIMIT_DEG

    for r in (r for r in factored if r.riser_type == "drilling" and r.load_case == case):
        assert set(r.values) == {"tension_n"}, r.station
        for name in ("angle_deg", "bending_moment_nm", "von_mises_pa"):
            assert f"small-angle limit {SMALL_ANGLE_LIMIT_DEG:g} deg" in r.reasons[name]
        assert any("the linear model is not valid there" in n for n in r.notes)
        assert r.static_status == NOT_COMPUTED


def test_drilling_operating_inside_the_limit_keeps_its_angles(factored):
    lower = one(factored, "drilling", "operating", "lower flex joint")
    assert lower.values["angle_deg"] < 10 and lower.static_status == "fail"
    assert not any("small-angle" in n for n in lower.notes)


def _three_term(od, t, te, moment, p_i, p_o):
    di = od - 2 * t
    a_i, a_o = math.pi / 4 * di**2, math.pi / 4 * od**2
    area, inertia = a_o - a_i, math.pi / 64 * (od**4 - di**4)
    s_a = (te + p_i * a_i - p_o * a_o) / area + abs(moment) * (od - t) / (2 * inertia)
    s_h = (p_i - p_o) * od / (2 * t) - p_i
    s_r = -(p_o * od + p_i * di) / (od + di)
    return math.sqrt(((s_a - s_h) ** 2 + (s_h - s_r) ** 2 + (s_r - s_a) ** 2) / 2)


@pytest.mark.parametrize("kind, name, mpa", [("scr", "scr-1500m-10in.yml", 178.20),
                                             ("slwr", "slwr-2000m-10in.yml", 176.58)])
def test_catenary_line_maximum_is_the_api_three_term_stress_at_the_hang_off(factored, kind, name, mpa):
    """Hang-off governs: T and H of the screen, curvature w H / T^2, 20 MPa inside, 0 outside."""
    from digitalmodel.riser_configuration_screen.workflow import screen
    from digitalmodel.riser_frame import adapters

    settings = adapters.config(name)["riser_configuration_screen"]
    selected = screen(settings)["ranked_candidates"][0]
    assert selected["feasible"]
    row = next(r for r in selected["offset_results"] if r["offset_m"] == 0)
    pipe, w = settings["pipe"], {**settings, **selected["configuration"]}["submerged_weight_n_m"]
    od, t, top, h = pipe["outer_diameter_m"], pipe["wall_thickness_m"], row["top_tension_n"], row["horizontal_tension_n"]
    ei = pipe["youngs_modulus_pa"] * math.pi / 64 * (od**4 - (od - 2 * t) ** 4)
    hand = _three_term(od, t, top, ei * w * h / top**2, pipe["internal_pressure_pa"], pipe["external_pressure_pa"])
    line = one(factored, kind, "operating", "line maximum")
    assert line.values["von_mises_pa"] == pytest.approx(hand, rel=1e-9)
    assert line.values["von_mises_pa"] / 1e6 == pytest.approx(mpa, abs=0.005)
    assert line.values["von_mises_utilisation"] == pytest.approx(hand / (2 / 3 * pipe["yield_strength_pa"]), rel=1e-9)


@pytest.mark.parametrize("field, bad", [("wall_thickness_m", float("nan")), ("wall_thickness_m", True),
                                        ("internal_pressure_pa", None), ("internal_pressure_pa", -1.0),
                                        ("outer_diameter_m", np.timedelta64(1, "s")),
                                        ("youngs_modulus_pa", complex(2e11, 0)), ("wall_thickness_m", "0.02"),
                                        ("wall_thickness_m", 0.2)])
def test_line_von_mises_refuses_bad_pipe_inputs(field, bad):
    from digitalmodel.riser_frame import adapters

    settings, row, conf = _scr_row()
    with pytest.raises((ValueError, TypeError)):
        adapters._line_von_mises({**settings["pipe"], field: bad}, conf, row)


def test_line_von_mises_takes_numpy_scalars_and_refuses_a_missing_field():
    from digitalmodel.riser_frame import adapters

    settings, row, conf = _scr_row()
    pipe = settings["pipe"]
    base = adapters._line_von_mises(pipe, conf, row)
    as_numpy = {**pipe, "internal_pressure_pa": np.int32(20_000_000), "wall_thickness_m": np.float64(0.021438)}
    assert adapters._line_von_mises(as_numpy, conf, row) == pytest.approx(base, rel=1e-12)
    with pytest.raises(KeyError):
        adapters._line_von_mises({k: v for k, v in pipe.items() if k != "external_pressure_pa"}, conf, row)
    with pytest.raises(ValueError):
        adapters._line_von_mises(pipe, conf, {**row, "top_tension_n": float("nan")})


def test_line_von_mises_treats_a_rounding_residue_arc_as_zero():
    from digitalmodel.riser_frame import adapters

    settings, row, conf = _scr_row()
    pipe = settings["pipe"]
    first, *rest = row["shape"]
    at_zero = {**row, "shape": [(0.0, *first[1:]), *rest]}
    residue = {**row, "shape": [(-1.36e-12, *first[1:]), *rest]}
    base = adapters._line_von_mises(pipe, conf, at_zero)
    assert adapters._line_von_mises(pipe, conf, residue) == pytest.approx(base, rel=1e-12)
    for bad in (-1e-3, float("nan"), None, True, np.timedelta64(1, "s")):
        with pytest.raises((ValueError, TypeError)):
            adapters._line_von_mises(pipe, conf, {**row, "shape": [(bad, *first[1:]), *rest]})


def test_scr_operating_gives_three_stations():
    stations = [r.station for r in runner.run(["scr"], ["operating"])]
    assert stations == ["hang-off", "touchdown", "line maximum"]


def _scr_row():
    from digitalmodel.riser_configuration_screen.workflow import screen
    from digitalmodel.riser_frame import adapters

    settings = adapters.config("scr-1500m-10in.yml")["riser_configuration_screen"]
    selected = screen(settings)["ranked_candidates"][0]
    row = next(r for r in selected["offset_results"] if r["offset_m"] == 0)
    return settings, row, {**settings, **selected["configuration"]}


# --- metocean -------------------------------------------------------------------------------------
def test_sea_states_come_from_the_held_rows():
    region = next(r for r in json.loads((ROOT / "data/regional_metocean/data.json").read_text())["regions"]
                  if r["id"] == "gom_west_central")
    extreme = load_cases.sea_state("extreme", "gom-west-central-deepwater")
    at = region["return_periods_years"].index(100)
    assert (extreme.hs_m, extreme.tp_s, extreme.current_m_s) == (
        region["extremes"]["hs_m"][at], region["extremes"]["tp_s"][at], region["extremes"]["surface_current_m_s"][at])
    operating = load_cases.sea_state("operating", "gom-west-central-deepwater")
    assert operating.current_m_s is None and "configuration" in operating.reasons["current_m_s"]
    record = {"id": "x", "hs_edges_m": [0, 1, 2], "tp_edges_s": [4, 6, 8], "counts": [[3, 1], [0, 6]]}
    # 10 counts; 0.9 non-exceedance = 9 counts: 4 in the first bin, 5 of 6 into the second
    assert load_cases.hs_at_non_exceedance(record, 0.9) == pytest.approx((1 + 5 / 6, 7.0))


def test_current_changes_the_hybrid_tower_row(rows):
    operating = one(rows, "hybrid_tower_slor", "operating", "gooseneck")
    extreme = one(rows, "hybrid_tower_slor", "extreme", "gooseneck")
    assert extreme.environment_applied and not operating.environment_applied
    assert extreme.values["angle_deg"] > operating.values["angle_deg"]
    assert one(rows, "drilling", "extreme", "lower flex joint").environment_applied


# --- refusal of bad inputs ------------------------------------------------------------------------
@pytest.mark.parametrize("factors", [{"no-such-factor": 1.0}, {CF_OPERATING: 0.0}, {CF_OPERATING: -1.0},
                                     {CF_OPERATING: float("nan")}, {CF_OPERATING: True}, {CF_OPERATING: "1.2"}])
def test_bad_factors_are_refused(factors):
    with pytest.raises(ValueError):
        runner.run(["completion_workover"], ["operating"], factors=factors)


@pytest.mark.parametrize("kwargs", [{"types": ["riser"]}, {"types": []}, {"load_cases": ["storm"]},
                                    {"site": "nowhere"}])
def test_bad_selections_are_refused(kwargs):
    with pytest.raises(ValueError):
        runner.run(**{"types": ["ttr"], **kwargs})


def _row(**overrides):
    base = dict(riser_type="ttr", load_case="operating", site="s", station="top", adapter="a",
                values={"tension_n": 1.0}, reasons={f: "gap" for f in ADAPTER_FIELDS if f != "tension_n"})
    return make_row(**{**base, **overrides})


@pytest.mark.parametrize("overrides", [
    {"values": {"tension_n": float("nan")}},
    {"values": {"tension_n": True}},
    {"values": {}},  # tension neither given nor excused
    {"values": {"tension_n": 1.0, "angle_deg": 2.0}},  # angle both given and excused
    {"reasons": {f: " " for f in ADAPTER_FIELDS if f != "tension_n"}},
    {"values": {"tension_n": 1.0, "stress": 2.0}},
    {"checks": {"x": -0.1}},
    {"station": ""},
])
def test_bad_rows_are_refused(overrides):
    with pytest.raises(ValueError):
        _row(**overrides)


def test_status_rules():
    assert _row().static_status == NOT_COMPUTED
    assert _row(checks={"x": 0.5}, required=("x",)).static_status == "pass"
    assert _row(checks={"x": 0.5}, required=("x", "von_mises")).static_status == NOT_COMPUTED
    failing = _row(checks={"x": 1.5}, required=("x", "von_mises"))
    assert (failing.static_status, failing.status, failing.governing_limit) == ("fail", "fail", "x")


def test_bad_catalogue_is_refused(tmp_path, monkeypatch):
    data = json.loads((load_cases.DATA / "data.json").read_text())
    data["load_cases"][0]["category"] = "storm"
    (tmp_path / "data.json").write_text(json.dumps(data))
    (tmp_path / "schema.json").write_text((load_cases.DATA / "schema.json").read_text())
    monkeypatch.setattr(load_cases, "DATA", tmp_path)
    load_cases.catalogue.cache_clear()
    try:
        with pytest.raises(ValueError):
            load_cases.catalogue()
    finally:
        monkeypatch.undo()
        load_cases.catalogue.cache_clear()


# --- generated files do not drift from the code ---------------------------------------------------
def test_inventory_yaml_matches_the_code():
    assert inventory.SOURCE.read_text(encoding="utf-8") == inventory.dump(inventory.generate())


def test_inventory_page_matches_the_yaml():
    import importlib.util

    spec = importlib.util.spec_from_file_location(
        "build_riser_inventory", ROOT / "scripts/riser_capability/build_riser_inventory.py")
    builder = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(builder)
    assert builder.OUTPUT.read_text(encoding="utf-8") == builder.render(builder.load_inventory())


def test_matrix_page_matches_the_runner(rows):
    assert runner.PAGE.read_text(encoding="utf-8") == runner.render(rows)


def test_design_case_factor_is_filed_under_api_rp_2rd():
    import yaml

    data = json.loads((ROOT / "data/riser_load_cases/data.json").read_text(encoding="utf-8"))
    cited = yaml.safe_load((ROOT / "data/riser_load_cases/sources.yml").read_text(encoding="utf-8"))["citations"]
    c_f = {k: v for k, v in data["factor_ids"].items() if v["symbol"] == "C_f"}
    assert set(c_f) == {f"api-rp-2rd.design-case-factor.{c}" for c in ("operating", "extreme", "survival", "accidental")}
    assert {v["code_id"] for v in c_f.values()} == {"API-RP-2RD"}
    assert set(cited) == {"API-RP-2RD", "DNV-ST-F201"} and "572aa.pdf" in cited["API-RP-2RD"]["secondary_url"]
    accidental = load_cases.load_case("accidental")
    assert "no accidental design case" in accidental["mapping_status"]
    assert "assumed" in c_f["api-rp-2rd.design-case-factor.accidental"]["use"]
    assert load_cases.design_case_factor_id("operating") == "api-rp-2rd.design-case-factor.operating"
