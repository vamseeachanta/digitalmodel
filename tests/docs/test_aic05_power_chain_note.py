"""Offline checks for the AIC-05 power chain note (issue #5855); no network.

Every computed check in records.yaml has its inputs pinned here to the cited
or stated value and its result recomputed from those pins. The grid-event and
pulse-requirement tables are pinned row by row. A wrong, missing, extra or
non-finite record therefore fails instead of being skipped, including a wrong
input whose stored result was recomputed to match it.
"""

import copy
import math
import numbers
import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-05-power-chain"


@pytest.fixture(scope="module")
def note():
    sources = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    records = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    markdown = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    return sources, records, markdown


def ohio_dct_minimum_demand(contract_mw):
    """Schedule DCT tiered minimum demand after the load ramp, in MW."""
    if contract_mw <= 25:
        raise ValueError("Schedule DCT tiers start above 25,000 kW")
    if contract_mw <= 75:
        return 15 + 0.85 * (contract_mw - 25)
    return min(57.5 + (contract_mw - 75), 0.85 * contract_mw)


def _pair(i):
    return i["eff_transformer"] * i["eff_rack"]


def _shelf(i):
    return i["active_modules"] * i["module_kw"]


# Assumed transformer efficiency (stage_efficiency) and S10 Table 9 rack minima, 480 VAC.
TRANSFORMER, RACK_50PCT, RACK_FULL = 0.985, 0.98, 0.97
# S12: six PSUs per shelf (p. 1); 5.5 kW at 220-277 VAC (p. 1), 4.5 kW at <=195 VAC (p. 2).
PSUS_PER_SHELF, PSU_KW_HIGH_LINE, PSU_KW_LOW_LINE = 6, 5.5, 4.5
# Assumed double-conversion UPS and the S21 eConversion vendor claim.
UPS_OLD, UPS_NEW = 0.96, 0.99
# S12: 96.5 % PSU efficiency from 30 to 100 % load at 277 VAC.
PSU_EFF = 0.965


def _chain(i):
    return i["eff_transformer"] * i["eff_ups"] * i["eff_psu"]

# id -> (pinned inputs, recomputation from them, absolute tolerance on the stored rounded value).
# The record's inputs must equal the pins, so a wrong rating fails even when the stored
# result was recomputed from it.
CHECKS = {
    "power_rack_loss_input_basis_kw": (
        {"p_in_kw": 1000, "eff": 0.98}, lambda i: i["p_in_kw"] * (1 - i["eff"]), 0.005),
    "power_rack_loss_output_basis_kw": (
        {"p_out_kw": 1000, "eff": 0.98}, lambda i: i["p_out_kw"] * (1 / i["eff"] - 1), 0.005),
    "pair_efficiency_lower_bound_50pct_load": (
        {"eff_transformer": TRANSFORMER, "eff_rack": RACK_50PCT}, _pair, 5e-6),
    "pair_efficiency_lower_bound_full_load": (
        {"eff_transformer": TRANSFORMER, "eff_rack": RACK_FULL}, _pair, 5e-6),
    "sst_97pct_wins_below_rack_eff": (
        {"eff_sst": 0.97, "eff_transformer": TRANSFORMER},
        lambda i: i["eff_sst"] / i["eff_transformer"], 5e-7),
    "pair_efficiency_compliant_rack_example": (
        {"eff_transformer": TRANSFORMER, "eff_rack": 0.986}, _pair, 5e-6),
    "orv3_shelf_n_plus_1_kw_220_277vac": (
        {"active_modules": PSUS_PER_SHELF - 1, "module_kw": PSU_KW_HIGH_LINE}, _shelf, 1e-9),
    "orv3_shelf_six_modules_kw_220_277vac": (
        {"active_modules": PSUS_PER_SHELF, "module_kw": PSU_KW_HIGH_LINE}, _shelf, 1e-9),
    "orv3_shelf_n_plus_1_kw_le_195vac": (
        {"active_modules": PSUS_PER_SHELF - 1, "module_kw": PSU_KW_LOW_LINE}, _shelf, 1e-9),
    "orv3_shelf_six_modules_kw_le_195vac": (
        {"active_modules": PSUS_PER_SHELF, "module_kw": PSU_KW_LOW_LINE}, _shelf, 1e-9),
    "annual_saving_fixed_output_gwh": (
        {"hours": 8760, "p_out_gw": 1, "eff_old": UPS_OLD, "eff_new": UPS_NEW},
        lambda i: i["hours"] * i["p_out_gw"] * (1 / i["eff_old"] - 1 / i["eff_new"]), 0.005),
    "annual_extra_output_fixed_input_gwh": (
        {"hours": 8760, "p_in_gw": 1, "eff_old": UPS_OLD, "eff_new": UPS_NEW},
        lambda i: i["hours"] * i["p_in_gw"] * (i["eff_new"] - i["eff_old"]), 0.005),
    # The note's example under S27 sheet 223: 50 MW contract, 45 MW highest demand in 11 months.
    "ohio_dct_floor_example_mw": (
        {"contract_mw": 50, "hpd_11m_mw": 45},
        lambda i: max(0.85 * i["hpd_11m_mw"], ohio_dct_minimum_demand(i["contract_mw"])), 1e-9),
    # F9 worked chains: assumed transformer x UPS x S12 PSU.
    "worked_chain_double_conversion": (
        {"eff_transformer": TRANSFORMER, "eff_ups": UPS_OLD, "eff_psu": PSU_EFF}, _chain, 5e-6),
    "worked_chain_econversion": (
        {"eff_transformer": TRANSFORMER, "eff_ups": UPS_NEW, "eff_psu": PSU_EFF}, _chain, 5e-6),
    # S10 sections 7-8: 45-90 s of battery backup at 1 MW.
    "bbu_energy_kwh": (
        {"p_kw": 1000, "seconds": [45, 90]},
        lambda i: [i["p_kw"] * s / 3600 for s in i["seconds"]], 1e-9),
}

# Mt. Diablo 1.0.0 Table 5 (S10 p. 16), merged vendor cells read down the column.
TABLE_5_ROWS = [
    ("175 % of TDP", "<2 ms load step", ["Meta", "Microsoft"]),
    ("180 % of TDP", "<0.5 ms load step", ["Google", "Meta", "Microsoft"]),
    ("150 % of TDP", "<50 ms load step", ["Google", "Meta", "Microsoft"]),
    ("100 % of TDP", "1 s moving average", ["Google", "Meta", "Microsoft"]),
]

# Every grid event, in file order: date -> pinned fields. Text values are pinned verbatim.
# 2022-12-07 to 2023-01 to 2025-09: S9 Table I (1,500-1,700 MW; not reported; >100 MW each).
# 2024-07-10: S4 p. 1, about 1,500 MW; S9 Table I, 25-30 substations.
# 2025-02-17: S26 p. 6, about 1.8 GW. 2026-07-22: S25 slides 2-4, 27-28; S26.
EVENTS = {
    "2022-12-07": {"load_mw": "1500-1700", "sources": ["S9"]},
    "2022-2023": {"load_mw": "not reported", "sources": ["S9"]},
    "2023-01 to 2025-09": {"load_mw": ">100 each", "sources": ["S9"]},
    "2024-07-10": {"load_mw": 1500, "sources": ["S4", "S9"]},
    "2025-02-17": {"load_mw": 1800, "sources": ["S26", "S5"]},
    "2026-07-22": {
        "load_mw": 3800,
        "reported_steps_mw": [2970, 1099],
        "reported_steps_sum_mw": 2970 + 1099,
        "dominion_net_estimate_mw": 17448 - 13579,
        "pjm_rto_load_change_mw": 99984 - 96205,
        "pjm_filing_estimate_mw": 3900,
        "sources": ["S25", "S5", "S9", "S26"],
    },
}
# (date, field, phrase the field must contain)
EVENT_PHRASES = [
    ("2024-07-10", "detail", "25-30 substations"),
    ("2026-07-22", "load_basis", "summary"),
]


def _is_number(x):
    return isinstance(x, numbers.Real) and not isinstance(x, bool) and math.isfinite(x)


def _matches(got, want, tol=0.0):
    """True if got equals the pin: lists item by item, text exactly, numbers finite and within tol."""
    if isinstance(want, list):
        return isinstance(got, (list, tuple)) and len(got) == len(want) and all(
            _matches(g, w, tol) for g, w in zip(got, want))
    if isinstance(want, str):
        return got == want
    return _is_number(got) and math.isclose(got, want, rel_tol=0.0, abs_tol=tol)


def computed_check_errors(records):
    errors = []
    by_id = {}
    for check in records.get("computed_checks") or []:
        cid = check.get("id")
        if cid in by_id:
            errors.append(f"{cid}: duplicate id")
        by_id[cid] = check
    errors += [f"{cid}: no offline recomputation" for cid in by_id if cid not in CHECKS]
    for cid, (pins, recompute, tol) in CHECKS.items():
        check = by_id.get(cid)
        if check is None:
            errors.append(f"{cid}: missing from records")
            continue
        inputs = check.get("inputs")
        if not (isinstance(inputs, dict) and inputs.keys() == pins.keys()
                and all(_matches(inputs[k], v) for k, v in pins.items())):
            errors.append(f"{cid}: inputs {inputs!r}, expected {pins!r}")
        expected = recompute(pins)
        if not _matches(check.get("value"), expected, tol):
            errors.append(f"{cid}: stored {check.get('value')!r}, recomputed {expected!r}")
    return errors


def pulse_row_errors(records):
    rows = (records.get("pulse_requirements") or {}).get("rows") or []
    got = [(r.get("requirement"), r.get("duration"), sorted(r.get("vendors") or [])) for r in rows]
    return [] if got == TABLE_5_ROWS else [f"pulse rows {got!r} differ from Table 5 {TABLE_5_ROWS!r}"]


def grid_event_errors(records):
    rows = records.get("grid_events") or []
    dates = [e.get("date") for e in rows]
    if dates != list(EVENTS):
        return [f"grid event dates {dates!r}, expected {list(EVENTS)!r}"]
    events = dict(zip(dates, rows))
    errors = [f"{date} {key}: {events[date].get(key)!r}, expected {want!r}"
              for date, pins in EVENTS.items() for key, want in pins.items()
              if not _matches(events[date].get(key), want)]
    errors += [f"{date} {field} must contain {phrase!r}" for date, field, phrase in EVENT_PHRASES
               if phrase not in str(events[date].get(field, ""))]
    return errors


def stage_status_errors(records):
    """Computed results live only in computed_checks, where they are recomputed."""
    return [f"stage_efficiency {r.get('stage')!r}: status computed is not checked here"
            for r in records.get("stage_efficiency") or [] if r.get("status") == "computed"]


def record_errors(records):
    return (computed_check_errors(records) + pulse_row_errors(records)
            + grid_event_errors(records) + stage_status_errors(records))


def test_sources_are_complete_and_cited(note):
    sources, _, markdown = note
    ids = [s["id"] for s in sources["sources"]]
    assert ids == [f"S{i}" for i in range(1, len(ids) + 1)]
    assert {s["status"] for s in sources["sources"]} <= {"read", "located_not_read"}
    cited = set(re.findall(r"\[(S\d+)\]", markdown))
    assert cited == set(ids)
    s22 = next(s for s in sources["sources"] if s["id"] == "S22")
    assert "billtext" in s22["url"] and "enrolled" in s22["citation"]


def test_computed_checks_reproduce(note):
    _, records, _ = note
    assert computed_check_errors(records) == []


def test_pulse_rows_match_table_5(note):
    _, records, _ = note
    assert pulse_row_errors(records) == []


def test_no_unchecked_computed_stage_rows(note):
    _, records, _ = note
    assert stage_status_errors(records) == []


def test_grid_event_values_and_bases(note):
    _, records, _ = note
    assert grid_event_errors(records) == []


def _check(records, cid):
    return next(c for c in records["computed_checks"] if c["id"] == cid)


def _event(records, date):
    return next(e for e in records["grid_events"] if e["date"] == date)


def _set_value(cid, value):
    def mutate(records):
        _check(records, cid)["value"] = value
    return mutate


def _set_input(cid, key, value):
    def mutate(records):
        _check(records, cid)["inputs"][key] = value
    return mutate


def _drop_input(cid, key):
    def mutate(records):
        del _check(records, cid)["inputs"][key]
    return mutate


def _drop_check(cid):
    def mutate(records):
        records["computed_checks"].remove(_check(records, cid))
    return mutate


def _add_unlisted_check(records):
    records["computed_checks"].append(
        {"id": "unlisted", "formula": "a", "inputs": {"a": 1}, "value": 1})


def _set_event(date, key, value):
    def mutate(records):
        _event(records, date)[key] = value
    return mutate


def _weaken_pulse_row(records):
    row = records["pulse_requirements"]["rows"][1]
    row["requirement"], row["duration"] = "120 % of TDP", "<5 ms load step"


def _drop_google(records):
    records["pulse_requirements"]["rows"][2]["vendors"].remove("Google")


def _drop_pulse_row(records):
    records["pulse_requirements"]["rows"].pop()


def _drop_column(column, table="computed_checks"):
    def mutate(records):
        for row in records[table]:
            row.pop(column, None)
    return mutate


def _set_shelf(cid, modules, module_kw):
    """A wrong but self-consistent shelf: inputs and total agree with each other."""
    def mutate(records):
        check = _check(records, cid)
        check["inputs"].update(active_modules=modules, module_kw=module_kw)
        check["value"] = modules * module_kw
    return mutate


def _drop_event(date):
    def mutate(records):
        records["grid_events"].remove(_event(records, date))
    return mutate


def _duplicate_event_with_wrong_load(records):
    wrong = copy.deepcopy(_event(records, "2024-07-10"))
    wrong["load_mw"] = 0
    records["grid_events"].append(wrong)


MUTATIONS = {
    # The second reader's three repros, which passed the previous tests.
    "fixed_input_output_zero": _set_value("annual_extra_output_fixed_input_gwh", 0),
    "pjm_summary_4068": _set_event("2026-07-22", "load_mw", 4068),
    "pulse_180_to_120_pct_5ms": _weaken_pulse_row,
    # Unusual inputs.
    "value_nan": _set_value("power_rack_loss_input_basis_kw", float("nan")),
    "input_nan": _set_input("annual_saving_fixed_output_gwh", "eff_old", float("nan")),
    "input_inf": _set_input("sst_97pct_wins_below_rack_eff", "eff_sst", float("inf")),
    "input_bool": _set_input("orv3_shelf_n_plus_1_kw_le_195vac", "active_modules", True),
    "input_string": _set_input("pair_efficiency_lower_bound_50pct_load", "eff_rack", "0.98"),
    "input_missing": _drop_input("ohio_dct_floor_example_mw", "hpd_11m_mw"),
    "input_empty_list": _set_input("bbu_energy_kwh", "seconds", []),
    "value_missing": _set_value("bbu_energy_kwh", None),
    "value_column_missing": _drop_column("value"),
    "inputs_column_missing": _drop_column("inputs"),
    "check_dropped": _drop_check("orv3_shelf_n_plus_1_kw_le_195vac"),
    "unlisted_check": _add_unlisted_check,
    "event_load_nan": _set_event("2026-07-22", "load_mw", float("nan")),
    "event_steps_reordered": _set_event("2026-07-22", "reported_steps_mw", [1099, 2970]),
    "pulse_vendor_dropped": _drop_google,
    "pulse_row_dropped": _drop_pulse_row,
    # Wrong figures that look plausible.
    "psu_low_line_uses_full_rating": _set_input("orv3_shelf_n_plus_1_kw_le_195vac", "module_kw", 5.5),
    "sst_threshold_wrong": _set_value("sst_97pct_wins_below_rack_eff", 0.98),
    "dct_flat_85pct": _set_value("ohio_dct_floor_example_mw", 42.5),
    # Round 3 repros: wrong inputs with a matching total, and the unchecked grid events.
    "psu_six_low_line_5_5kw_33kw": _set_shelf("orv3_shelf_six_modules_kw_le_195vac", 6, 5.5),
    "psu_n_plus_1_high_line_6_modules": _set_shelf("orv3_shelf_n_plus_1_kw_220_277vac", 6, 5.5),
    "psu_six_high_line_4_5kw": _set_shelf("orv3_shelf_six_modules_kw_220_277vac", 6, 4.5),
    "psu_n_plus_1_low_line_4_modules": _set_shelf("orv3_shelf_n_plus_1_kw_le_195vac", 4, 4.5),
    "rack_eff_raised_consistently": lambda r: (
        _set_input("pair_efficiency_lower_bound_50pct_load", "eff_rack", 0.99)(r),
        _set_value("pair_efficiency_lower_bound_50pct_load", 0.97515)(r)),
    "input_bool_for_one": _set_input("annual_saving_fixed_output_gwh", "p_out_gw", True),
    "input_extra_key": _set_input("bbu_energy_kwh", "margin", 1),
    "event_2024_load_zero": _set_event("2024-07-10", "load_mw", 0),
    "event_2024_load_nan": _set_event("2024-07-10", "load_mw", float("nan")),
    "event_west_texas_dropped": _drop_event("2022-12-07"),
    "event_west_texas_low_end_only": _set_event("2022-12-07", "load_mw", 1500),
    "event_unreported_given_number": _set_event("2022-2023", "load_mw", 0),
    "event_ercot_threshold_changed": _set_event("2023-01 to 2025-09", "load_mw", ">10 each"),
    "event_date_changed": _set_event("2022-12-07", "date", "2022-12-08"),
    "event_duplicate_wrong_load": _duplicate_event_with_wrong_load,
    "event_load_column_missing": _drop_column("load_mw", "grid_events"),
    "event_source_dropped": _set_event("2024-07-10", "sources", ["S9"]),
    "events_table_missing": lambda r: r.pop("grid_events"),
    # Round 4 repros: the worked chain results must be recomputed.
    "worked_chain_double_conversion_zero": _set_value("worked_chain_double_conversion", 0),
    "worked_chain_econversion_equals_old": _set_value("worked_chain_econversion", 0.912504),
    "worked_chain_econversion_ups_nan": _set_input("worked_chain_econversion", "eff_ups", float("nan")),
    "worked_chain_ups_swapped_consistently": lambda r: (
        _set_input("worked_chain_econversion", "eff_ups", UPS_OLD)(r),
        _set_value("worked_chain_econversion", 0.912504)(r)),
    "stage_row_marked_computed": lambda r: r["stage_efficiency"].append(
        {"stage": "worked chain", "value": 0, "status": "computed"}),
}


@pytest.mark.parametrize("name", sorted(MUTATIONS))
def test_incorrect_records_are_caught(note, name):
    _, records, _ = note
    mutated = copy.deepcopy(records)
    MUTATIONS[name](mutated)
    assert record_errors(mutated), name


def test_numpy_scalar_records_still_pass(note):
    np = pytest.importorskip("numpy")
    _, records, _ = note
    mutated = copy.deepcopy(records)

    def to_numpy(v):
        if isinstance(v, list):
            return [to_numpy(x) for x in v]
        if isinstance(v, bool) or not isinstance(v, (int, float)):
            return v
        return np.int32(v) if isinstance(v, int) else np.float64(v)

    for check in mutated["computed_checks"]:
        check["inputs"] = {k: to_numpy(v) for k, v in check["inputs"].items()}
        check["value"] = to_numpy(check["value"])
    for event in mutated["grid_events"]:
        event.update({k: to_numpy(v) for k, v in event.items()})
    assert record_errors(mutated) == []
    # NumPy types must not hide a wrong but self-consistent pair either.
    shelf = _check(mutated, "orv3_shelf_n_plus_1_kw_le_195vac")
    shelf["inputs"]["active_modules"], shelf["value"] = np.int32(6), np.float64(27.0)
    _event(mutated, "2024-07-10")["load_mw"] = np.int32(1700)
    errors = record_errors(mutated)
    assert any(e.startswith("orv3_shelf_n_plus_1_kw_le_195vac: inputs") for e in errors), errors
    assert any(e.startswith("2024-07-10 load_mw") for e in errors), errors


def test_note_states_corrected_figures(note):
    _, _, markdown = note
    for phrase in ("fully air-cooled", "20.4 kW", "96.53 %", "276.5 GWh",
                   "38.25 MW", "4,069 MW", "3,779 MW", "3,869 MW",
                   "5,000 kVA", "UPS transformer used within a UPS", "steel in distribution transformers",
                   "lower bound for a compliant pair", "0.97 / 0.985 = 98.48 %",
                   "0.985 x 0.986 = 97.121 %", "loses by 0.121 point", "unknown at both loads",
                   "at 220 to 277 VAC input and 100 % load", "4.5 kW at 195 VAC or less",
                   "5 x 4.5 = 22.5 kW", "at least 2.5 kW short",
                   "72 x 65 J = 4,680 J", "about 47 ms", "100 kJ", "one option",
                   "| 0.9125 |", "| 0.9410 (2.85 points"):
        assert phrase.lower() in markdown.lower(), phrase
    for stale in ("liquid-cooled load", "about 97.5 %", "about 263 GWh",
                  "earns the large-load treatment", "up to 2,500 kVA",
                  "75 % of the market", "wins by 0.47 point", "SST break-even",
                  "each fed by single-phase 180 to 305 VAC", "It holds up for at least 20 ms.",
                  "need batteries (from [S13])"):
        assert stale not in markdown, stale
