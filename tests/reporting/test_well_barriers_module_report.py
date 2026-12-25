"""Hand-calculation oracle and delivery-integrity checks for the report (#7864)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_well_barriers_module_report.py"
REPORT = ROOT / "docs/reports/modules/well_barriers"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")


def builder():
    spec = importlib.util.spec_from_file_location("well_barriers_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand_pressure(times, pressures, test, hold, allowed):
    """Independent hold evaluation: linear end value, minimum over the hold."""
    end_time = times[0] + hold
    if times[-1] < end_time:
        end, window = pressures[-1], list(pressures)
    else:
        for (t0, p0), (t1, p1) in zip(zip(times, pressures), zip(times[1:], pressures[1:])):
            if t0 <= end_time <= t1:
                end = p0 + (p1 - p0) * (end_time - t0) / (t1 - t0)
                break
        window = [p for t, p in zip(times, pressures) if t <= end_time] + [end]
    decline = pressures[0] - end
    defects = []
    if min(window) < test:
        defects.append("below_test_pressure")
    if decline > allowed:
        defects.append("decline")
    if times[-1] < end_time:
        defects.append("short_record")
    return {"end_pressure": end, "decline": decline, "minimum_pressure": min(window),
            "defects": defects, "passes": not defects}


def hand_bond(depths, index, min_index, min_length):
    """Independent run search: a segment is bonded when both ends are bonded."""
    runs, top = [], None
    for z0, z1, b0, b1 in zip(depths, depths[1:], index, index[1:]):
        if b0 >= min_index and b1 >= min_index:
            top = z0 if top is None else top
            base = z1
        elif top is not None:
            runs.append((top, base))
            top = None
    if top is not None:
        runs.append((top, base))
    longest = max(runs, key=lambda r: r[1] - r[0], default=None)
    length = 0.0 if longest is None else longest[1] - longest[0]
    return {"longest_bonded_length": length,
            "bonded_top": None if longest is None else longest[0],
            "total_bonded_length": sum(b - t for t, b in runs),
            "passes": longest is not None and length >= min_length}


def assert_oracle(data):
    i = data["inputs"]
    pt, cb = i["pressure_test"], i["cement_bond"]
    # Worked example by hand: the hold ends on the 30 min reading, 4964 psi.
    w = data["pressure_worked"]
    assert (w["start_pressure"], w["end_pressure"], w["decline"]) == (5000.0, 4964.0, 36.0)
    assert w["minimum_pressure"] == 4964.0 and w["passes"] and w["defects"] == []
    b = data["bond_worked"]
    assert (b["longest_bonded_length"], b["bonded_top"], b["bonded_base"]) == (12.0, 2010.0, 2022.0)
    assert (b["total_bonded_length"], b["logged_length"]) == (18.0, 30.0) and b["passes"]
    for hold, row in zip(pt["sweep_hold_minutes"], data["pressure_hold_sweep"], strict=True):
        exp = hand_pressure(pt["times_min"], pt["pressures_psi"], pt["test_pressure"],
                            hold, pt["allowed_decline"])
        for key in ("end_pressure", "decline", "minimum_pressure"):
            assert row[key] == pytest.approx(exp[key], rel=1e-12)
        assert row["defects"] == exp["defects"] and row["passes"] is exp["passes"]
    for allowed, row in zip(pt["sweep_allowed_decline"], data["pressure_decline_sweep"], strict=True):
        exp = hand_pressure(pt["times_min"], pt["pressures_psi"], pt["test_pressure"],
                            pt["hold_minutes"], allowed)
        assert row["defects"] == exp["defects"] and row["passes"] is exp["passes"]
    for k, row in zip(cb["sweep_min_bond_index"], data["bond_index_sweep"], strict=True):
        exp = hand_bond(cb["depths_m"], cb["bond_index"], k, cb["min_bonded_length_m"])
        for key, value in exp.items():
            assert row[key] == pytest.approx(value, rel=1e-12) if isinstance(value, float) else row[key] == value
    for length, row in zip(cb["sweep_min_bonded_length_m"], data["bond_length_sweep"], strict=True):
        exp = hand_bond(cb["depths_m"], cb["bond_index"], cb["min_bond_index"], length)
        assert row["passes"] is exp["passes"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["pressure_hold_sweep"][1]["end_pressure"] += 0.01
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_manifest_binds_artifacts_and_sources():
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for name, digest in manifest["artifacts"].items():
        assert hashlib.sha256((REPORT / name).read_bytes()).hexdigest() == digest, name
    for path, digest in manifest["sources"].items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path


def test_report_has_ten_sections_revision_table_and_index_pointer():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
    assert "reports/modules/well_barriers/index.html" in (ROOT / "docs/README.md").read_text(encoding="utf-8")


def assert_plug_oracle(data):
    # Revision B, synthetic rules (not a standard value): the required interval is
    # base = reference + min_below, top = min(reference - min_above, base - min_length).
    pp = data["plug_placement"]
    rules = pp["inputs"]["rules"]
    for zone in pp["inputs"]["zones"]:
        r = rules[zone["kind"]]
        base = zone["reference_md_m"] + r["min_below_reference_md_m"]
        top = min(zone["reference_md_m"] - r["min_above_reference_md_m"],
                  base - r["min_plug_length_md_m"])
        assert pp["required"][zone["zone_id"]] == [top, base]
    assert pp["required"] == {"res-1": [2970.0, 3000.0], "lt-1": [1985.0, 2015.0]}
    for check in pp["checks"]:
        zone = next(z for z in pp["inputs"]["zones"] if z["zone_id"] == check["zone_id"])
        r, ref = rules[zone["kind"]], zone["reference_md_m"]
        top, base = check["top_md_m"], check["base_md_m"]
        defects = [name for name, short in (
            ("plug_length", base - top < r["min_plug_length_md_m"]),
            ("above_reference", ref - top < r["min_above_reference_md_m"]),
            ("below_reference", base - ref < r["min_below_reference_md_m"])) if short]
        assert check["defects"] == defects
        assert check["passes"] is (not defects)
    assert [c["passes"] for c in pp["checks"]] == [True, False, True]
    assert pp["flow_zone"] == {"zone_id": "res-1", "reference_md_m": 3000.0, "required_barriers": 2,
                               "min_plug_length_md_m": 30.0, "min_above_zone_md_m": 15.0}
    assert pp["refusal"].startswith("ValueError: rule for kind 'reservoir' cannot be met below MD 0")


def test_committed_plug_placement_matches_hand_calculation():
    assert_plug_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_plug_placement_matches_hand_calculation():
    assert_plug_oracle(builder().calculate())


def test_wrong_plug_value_fails_oracle():
    data = builder().calculate()
    data["plug_placement"]["required"]["lt-1"][0] += 1.0
    with pytest.raises(AssertionError):
        assert_plug_oracle(data)


def test_report_records_revision_b_plug_placement():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<td>B</td>", "Table 10.", "required_plug_interval", "cannot be met below MD 0"):
        assert marker in page


def hand_states(states, required):
    """Independent two_barrier evaluation (revision C), without the module.

    An element name unverified anywhere in a state rejects every envelope that
    names it; the independent set is the first element-disjoint combination of
    ``required`` qualified envelopes in input order (itertools order).
    """
    from itertools import combinations

    out = {}
    for state in states:
        envs = state["envelopes"]
        bad = {name for e in envs for name, ok in e["elements"] if not ok}
        qualified = [e for e in envs if not {n for n, _ in e["elements"]} & bad]
        rejected = [[e["name"], [n for n, _ in e["elements"] if n in bad]]
                    for e in envs if e not in qualified]
        counts = {}
        for e in qualified:
            for n, _ in e["elements"]:
                counts[n] = counts.get(n, 0) + 1
        shared = sorted(n for n, k in counts.items() if k > 1)
        independent = next((
            [e["name"] for e in combo] for combo in combinations(qualified, required)
            if sum(len(e["elements"]) for e in combo)
            == len({n for e in combo for n, _ in e["elements"]})), [])
        defects = []
        if len(qualified) < required:
            defects.append("envelope_count")
        elif not independent:
            defects.append("shared_element")
        out[state["name"]] = {"qualified": [e["name"] for e in qualified], "rejected": rejected,
                              "shared": shared, "independent": independent,
                              "defects": defects, "passes": not defects}
    return out


def assert_two_barrier_oracle(data):
    tb = data["two_barrier"]
    states = tb["inputs"]["states"]
    for required, run in zip(tb["inputs"]["sweep_required"], tb["sweep"], strict=True):
        exp = hand_states(states, required)
        assert run["required_envelopes"] == required
        assert [s["state"] for s in run["states"]] == [s["name"] for s in states]
        for got in run["states"]:
            e = exp[got["state"]]
            assert got["qualified_envelopes"] == e["qualified"]
            assert got["rejected_envelopes"] == e["rejected"]
            assert got["shared_elements"] == e["shared"]
            assert got["independent_envelopes"] == e["independent"]
            assert got["defects"] == e["defects"] and got["passes"] is e["passes"]
        assert run["failed_states"] == [n for n, e in exp.items() if not e["passes"]]
        assert run["passes"] is all(e["passes"] for e in exp.values())
    # Worked example at two required envelopes, by hand (section 5).
    base = {s["state"]: s for s in tb["sweep"][tb["inputs"]["sweep_required"].index(2)]["states"]}
    assert [n for n, s in base.items() if s["passes"]] == ["production", "shut-in", "injection"]
    assert base["shut-in"]["rejected_envelopes"] == [["primary", ["DHSV"]]]
    assert base["injection"]["independent_envelopes"] == ["primary", "tertiary"]
    assert base["injection"]["shared_elements"] == ["casing", "packer"]
    assert base["workover"]["defects"] == ["shared_element"]
    assert base["tripping"]["defects"] == ["envelope_count"]
    assert base["suspended"]["rejected_envelopes"] == [["primary", ["casing"]],
                                                       ["secondary", ["casing"]]]
    assert tb["refusals"] == {
        "duplicate_envelope": "ValueError: duplicate name in envelopes",
        "required_zero": "ValueError: required_envelopes must be finite and positive, got 0",
        "required_float": "TypeError: required_envelopes must be an integer",
    }


def test_committed_two_barrier_matches_hand_calculation():
    assert_two_barrier_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_two_barrier_matches_hand_calculation():
    assert_two_barrier_oracle(builder().calculate())


def test_wrong_two_barrier_value_fails_oracle():
    data = builder().calculate()
    data["two_barrier"]["sweep"][1]["states"][0]["shared_elements"].append("tubing")
    with pytest.raises(AssertionError):
        assert_two_barrier_oracle(data)


def test_report_records_revision_c_two_barrier():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<td>C</td>", "Table 11.", "Table 12.", "assess_well_states", "F5, open", "F6, open"):
        assert marker in page
