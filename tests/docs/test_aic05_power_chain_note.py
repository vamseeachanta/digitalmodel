"""Offline checks for the AIC-05 power chain note (issue #5855); no network.

Every computed check in records.yaml must have a recomputation here, and the
grid-event and pulse-requirement tables are pinned to their cited values, so a
wrong, missing or non-finite record fails instead of being skipped.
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


# id -> (recomputation from the record's inputs, absolute tolerance on the stored rounded value)
RECOMPUTE = {
    "power_rack_loss_input_basis_kw": (lambda i: i["p_in_kw"] * (1 - i["eff"]), 0.005),
    "power_rack_loss_output_basis_kw": (lambda i: i["p_out_kw"] * (1 / i["eff"] - 1), 0.005),
    "pair_efficiency_lower_bound_50pct_load": (_pair, 5e-6),
    "pair_efficiency_lower_bound_full_load": (_pair, 5e-6),
    "sst_97pct_wins_below_rack_eff": (lambda i: i["eff_sst"] / i["eff_transformer"], 5e-7),
    "pair_efficiency_compliant_rack_example": (_pair, 5e-6),
    "orv3_shelf_n_plus_1_kw_220_277vac": (_shelf, 1e-9),
    "orv3_shelf_six_modules_kw_220_277vac": (_shelf, 1e-9),
    "orv3_shelf_n_plus_1_kw_le_195vac": (_shelf, 1e-9),
    "orv3_shelf_six_modules_kw_le_195vac": (_shelf, 1e-9),
    "annual_saving_fixed_output_gwh": (
        lambda i: i["hours"] * i["p_out_gw"] * (1 / i["eff_old"] - 1 / i["eff_new"]), 0.005),
    "annual_extra_output_fixed_input_gwh": (
        lambda i: i["hours"] * i["p_in_gw"] * (i["eff_new"] - i["eff_old"]), 0.005),
    "ohio_dct_floor_example_mw": (
        lambda i: max(0.85 * i["hpd_11m_mw"], ohio_dct_minimum_demand(i["contract_mw"])), 1e-9),
    "bbu_energy_kwh": (lambda i: [i["p_kw"] * s / 3600 for s in i["seconds"]], 1e-9),
}

# Mt. Diablo 1.0.0 Table 5 (S10 p. 16), merged vendor cells read down the column.
TABLE_5_ROWS = [
    ("175 % of TDP", "<2 ms load step", ["Meta", "Microsoft"]),
    ("180 % of TDP", "<0.5 ms load step", ["Google", "Meta", "Microsoft"]),
    ("150 % of TDP", "<50 ms load step", ["Google", "Meta", "Microsoft"]),
    ("100 % of TDP", "1 s moving average", ["Google", "Meta", "Microsoft"]),
]

# 22 Jul 2026 event (S25 slides 2-4, 27-28; S26).
JULY_2026_EVENT = {
    "load_mw": 3800,
    "reported_steps_mw": [2970, 1099],
    "reported_steps_sum_mw": 2970 + 1099,
    "dominion_net_estimate_mw": 17448 - 13579,
    "pjm_rto_load_change_mw": 99984 - 96205,
    "pjm_filing_estimate_mw": 3900,
}


def _is_number(x):
    return isinstance(x, numbers.Real) and not isinstance(x, bool) and math.isfinite(x)


def _as_list(x):
    return list(x) if isinstance(x, (list, tuple)) else [x]


def _numeric(x):
    items = _as_list(x)
    return bool(items) and all(_is_number(v) for v in items)


def computed_check_errors(records):
    errors = []
    by_id = {}
    for check in records.get("computed_checks") or []:
        cid = check.get("id")
        if cid in by_id:
            errors.append(f"{cid}: duplicate id")
        by_id[cid] = check
    errors += [f"{cid}: missing from records" for cid in RECOMPUTE if cid not in by_id]
    errors += [f"{cid}: no offline recomputation" for cid in by_id if cid not in RECOMPUTE]
    for cid, (recompute, tol) in RECOMPUTE.items():
        check = by_id.get(cid)
        if check is None:
            continue
        inputs = check.get("inputs")
        if not isinstance(inputs, dict) or not inputs:
            errors.append(f"{cid}: no inputs")
            continue
        bad = [k for k, v in inputs.items() if not _numeric(v)]
        if bad:
            errors.append(f"{cid}: non-numeric or non-finite inputs {bad}")
            continue
        try:
            expected = _as_list(recompute(inputs))
        except (KeyError, TypeError, ValueError, ZeroDivisionError) as exc:
            errors.append(f"{cid}: cannot recompute ({exc!r})")
            continue
        stored = check.get("value")
        got = _as_list(stored) if stored is not None else []
        ok = len(got) == len(expected) and all(
            _is_number(g) and math.isclose(g, e, rel_tol=0.0, abs_tol=tol)
            for g, e in zip(got, expected))
        if not ok:
            errors.append(f"{cid}: stored {stored!r}, recomputed {expected!r}")
    return errors


def pulse_row_errors(records):
    rows = (records.get("pulse_requirements") or {}).get("rows") or []
    got = [(r.get("requirement"), r.get("duration"), sorted(r.get("vendors") or [])) for r in rows]
    return [] if got == TABLE_5_ROWS else [f"pulse rows {got!r} differ from Table 5 {TABLE_5_ROWS!r}"]


def grid_event_errors(records):
    errors = []
    events = {e.get("date"): e for e in records.get("grid_events") or []}
    july26 = events.get("2026-07-22") or {}
    for key, want in JULY_2026_EVENT.items():
        got = july26.get(key)
        if isinstance(want, list):
            same = isinstance(got, list) and len(got) == len(want) and all(
                _is_number(g) and g == w for g, w in zip(got, want))
        else:
            same = _is_number(got) and got == want
        if not same:
            errors.append(f"2026-07-22 {key}: {got!r}, expected {want!r}")
    if "summary" not in str(july26.get("load_basis", "")):
        errors.append("2026-07-22 load_basis must name PJM's summary")
    feb25 = events.get("2025-02-17") or {}
    if not (_is_number(feb25.get("load_mw")) and feb25["load_mw"] == 1800):
        errors.append(f"2025-02-17 load_mw: {feb25.get('load_mw')!r}, expected 1800")
    if "S26" not in (feb25.get("sources") or []):
        errors.append("2025-02-17 must cite S26")
    if "25-30 substations" not in str((events.get("2024-07-10") or {}).get("detail", "")):
        errors.append("2024-07-10 detail must give 25-30 substations")
    return errors


def record_errors(records):
    return computed_check_errors(records) + pulse_row_errors(records) + grid_event_errors(records)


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


def _drop_column(column):
    def mutate(records):
        for check in records["computed_checks"]:
            check.pop(column, None)
    return mutate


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
    event = _event(mutated, "2026-07-22")
    for key in JULY_2026_EVENT:
        event[key] = to_numpy(event[key])
    assert record_errors(mutated) == []


def test_note_states_corrected_figures(note):
    _, _, markdown = note
    for phrase in ("fully air-cooled", "20.4 kW", "96.53 %", "276.5 GWh",
                   "38.25 MW", "4,069 MW", "3,779 MW", "3,869 MW",
                   "5,000 kVA", "UPS transformer used within a UPS", "steel in distribution transformers",
                   "lower bound for a compliant pair", "0.97 / 0.985 = 98.48 %",
                   "0.985 x 0.986 = 97.121 %", "loses by 0.121 point", "unknown at both loads",
                   "at 220 to 277 VAC input and 100 % load", "4.5 kW at 195 VAC or less",
                   "5 x 4.5 = 22.5 kW", "at least 2.5 kW short"):
        assert phrase.lower() in markdown.lower(), phrase
    for stale in ("liquid-cooled load", "about 97.5 %", "about 263 GWh",
                  "earns the large-load treatment", "up to 2,500 kVA",
                  "75 % of the market", "wins by 0.47 point", "SST break-even",
                  "each fed by single-phase 180 to 305 VAC", "It holds up for at least 20 ms."):
        assert stale not in markdown, stale
