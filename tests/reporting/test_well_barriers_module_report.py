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
    assert (ROOT / "docs/reports/modules/well_barriers/index.html").is_file()


def assert_plug_oracle(data):
    # Revisions B and G, synthetic rules (not a standard value): the rule is feasible
    # only when reference >= min_above; base0 = reference + min_below,
    # top = max(0, min(reference - min_above, base0 - min_length)),
    # base = max(base0, top + min_length).
    pp = data["plug_placement"]
    rules = pp["inputs"]["rules"]

    def interval(ref, r):
        assert ref >= r["min_above_reference_md_m"]
        base0 = ref + r["min_below_reference_md_m"]
        top = max(0.0, min(ref - r["min_above_reference_md_m"], base0 - r["min_plug_length_md_m"]))
        return [top, max(base0, top + r["min_plug_length_md_m"])]

    for zone in pp["inputs"]["zones"]:
        assert pp["required"][zone["zone_id"]] == interval(zone["reference_md_m"], rules[zone["kind"]])
    assert pp["required"] == {"res-1": [2970.0, 3000.0], "lt-1": [1985.0, 2015.0]}
    # Revision G: a shallow but feasible reservoir reference, 20 m >= 15 m, is clamped
    # at MD 0 and the base extends to 0 + 30 = 30 m.
    assert pp["shallow_feasible"] == interval(pp["inputs"]["shallow_feasible_reference_md_m"],
                                              rules["reservoir"])
    assert pp["shallow_feasible"] == [0.0, 30.0]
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


def test_report_plug_refusals_match_api():
    from digitalmodel.well.barriers.plug_placement import PlugRule, PlugZone

    with pytest.raises(TypeError):
        PlugZone("z", "reservoir", True)
    with pytest.raises(TypeError):
        PlugRule(2, True, 15, 0, "synthetic")
    with pytest.raises(ValueError):
        PlugRule(True, 30, 15, 0, "synthetic")
    with pytest.raises(ValueError):
        PlugZone("z", "reservoir", -1)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "A Boolean depth or length raises TypeError" in page
    assert "A Boolean barrier count, an out-of-range depth or length" in page


def test_report_states_feasibility_clamp_and_base_extension():
    # Revision G: the page must describe the final rule, not the bare revision B equation.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    text = page.split("<b>Plug placement (revision B).</b>")[1].split("</p>")[0]
    assert "reference ≥ min_above" in text
    assert "max(0, min(reference − min_above, reference + min_below − min_length))" in text
    assert "base = max(reference + min_below, top + min_length)" in text
    assert "at a reference of 20.0 m" in text and "0.0 to 30.0 m" in text
    assert "min(−5.0, −20.0)" not in text
    assert "10.0 m is shallower than the 15.0 m above-minimum" in text


def test_report_cement_bond_scope():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    finding = page.split("<b>F4, open.</b>")[1].split("</li>")[0]
    assert "does not locate the run" in finding
    assert "Table 10" in finding


def test_report_records_revision_b_plug_placement():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<td>B</td>", "Table 10.", "required_plug_interval", "cannot be met below MD 0"):
        assert marker in page


def hand_permanent(zone, barriers, gas_migration, casing_pressure):
    """Independent permanent-envelope screen from the module's stated equations.

    Length = base - top; cover = max(0, min(base, zone top) - top), strictly
    positive; formation integrity strictly above the pressure below, at base.
    """
    c = zone["criteria"]
    qualified, rejected = [], []
    for b in barriers:
        defects = []
        if b["base_md_m"] - b["top_md_m"] < c["min_plug_length_md_m"]:
            defects.append("plug_length")
        cover = max(0.0, min(b["base_md_m"], zone["top_md_m"]) - b["top_md_m"])
        if cover <= 0.0 or cover < c["min_above_zone_md_m"]:
            defects.append("above_zone")
        if not b["formation_integrity_at_base_mpa"] > b["maximum_pressure_below_at_base_mpa"]:
            defects.append("formation_strength")
        if not b["rock_to_rock_verified"]:
            defects.append("rock_to_rock")
        if not b["placement_verified"]:
            defects.append("placement")
        (rejected.append([b["barrier_id"], defects]) if defects else qualified.append(b))
    flags = set()
    if len(qualified) < c["required_barriers"]:
        flags.add("barrier_count")
    for i, a in enumerate(qualified):
        for b in qualified[i + 1:]:
            if (a["independence_group"] == b["independence_group"]
                    or max(a["top_md_m"], b["top_md_m"]) < min(a["base_md_m"], b["base_md_m"])):
                flags.add("independence_not_established")
    global_flags = [f for v, t, u in ((gas_migration, "gas_migration", "gas_migration_unknown"),
                                      (casing_pressure, "sustained_casing_pressure", "casing_pressure_unknown"))
                    for f in ([u] if v is None else [t] if v else [])]
    return {"qualified": [b["barrier_id"] for b in qualified],
            "margins_mpa": [b["formation_integrity_at_base_mpa"] - b["maximum_pressure_below_at_base_mpa"]
                            for b in qualified],
            "rejected": rejected, "flags": sorted(flags), "global_flags": global_flags,
            "meets_screen": not flags and not global_flags}


def assert_permanent_oracle(data):
    # Revision C, synthetic envelopes (not a well or a standard value).
    pm = data["permanent"]
    zone, barriers = pm["inputs"]["zone"], {b["barrier_id"]: b for b in pm["inputs"]["barriers"]}
    for case in pm["cases"]:
        chosen = [dict(barriers[k], **case.get("override", {}).get(k, {})) for k in case["barrier_ids"]]
        exp = hand_permanent(zone, chosen, case["gas_migration"], case["sustained_casing_pressure"])
        for key, value in exp.items():
            assert case[key] == value, (case["case"], key)
    by_case = {c["case"]: c for c in pm["cases"]}
    base = by_case["base"]
    assert base["qualified"] == ["P1", "P2"] and base["margins_mpa"] == [5.0, 4.0]
    assert base["rejected"] == [["P3", ["plug_length", "rock_to_rock"]],
                                ["P4", ["above_zone", "formation_strength"]]]
    assert base["meets_screen"] is True
    assert by_case["shared_job"]["flags"] == ["independence_not_established"]
    assert by_case["one_envelope"]["flags"] == ["barrier_count"]
    assert by_case["gas_unknown"]["global_flags"] == ["gas_migration_unknown"]
    assert [c["meets_screen"] for c in pm["cases"]] == [True, False, False, False]


def test_committed_permanent_matches_hand_calculation():
    assert_permanent_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_permanent_matches_hand_calculation():
    assert_permanent_oracle(builder().calculate())


def test_wrong_permanent_value_fails_oracle():
    data = builder().calculate()
    data["permanent"]["cases"][0]["margins_mpa"][1] += 0.5
    with pytest.raises(AssertionError):
        assert_permanent_oracle(data)


def test_report_distinguishes_overlap_from_rejection():
    report = builder()
    report.INPUTS["permanent"]["barriers"][1]["base_md_m"] = 2950.0  # 10 m overlap
    base = report.calculate()["permanent"]["cases"][0]
    assert base["qualified"] == ["P1", "P2"]
    assert [name for name, _ in base["rejected"]] == ["P3", "P4"]
    assert base["flags"] == ["independence_not_established"] and not base["meets_screen"]
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "overlapping qualified envelopes in the same zone remain qualified" in page
    assert "rejects overlapping envelopes" not in page


def test_report_records_revision_c_permanent():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<td>C</td>", "Table 11.", "screen_permanent_barriers", "independence_not_established"):
        assert marker in page


def hand_states(states, required):
    """Independent two_barrier evaluation (revision D), without the module.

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


def test_report_records_revision_d_two_barrier():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<td>D</td>", "Table 13.", "Table 14.", "assess_well_states", "F5, open", "F6, open"):
        assert marker in page


def hand_leak(inputs, case):
    """Independent leak_path evaluation (revision E), without the module.

    Integrate the exponential per band (1 for a known-failed event); a connection
    is active for an external leak, a closed valve's closed leak, an open
    valve's failure to close on demand, or an open eventless conduit. Simple
    paths give event sets; supersets are dropped; the union probability is
    inclusion-exclusion over the minimal sets; risk = union * weight.
    """
    from itertools import combinations

    events = {e["event_id"]: dict(e, **case.get("event_overrides", {}).get(e["event_id"], {}))
              for e in inputs["events"]}
    connections = case.get("connections", inputs["connections"])
    from math import exp

    def mean(x):
        return 1 - (1 - exp(-x)) / x if x else 0

    q = {}
    for name, e in events.items():
        q[name] = {b: 1.0 if e["known_failed"] else mean(e[f"rate_{b}_per_hour"] * e["proof_test_interval_h"])
                   for b in ("low", "nominal", "high")}

    def active(c):
        if c["event_id"] is None:
            return True
        mode = events[c["event_id"]]["mode"]
        return (mode == "external_leak" or (mode == "leak_in_closed_position" and c["valve_state"] == "closed")
                or (mode == "failure_to_close" and c["valve_state"] == "open" and c["closure_demanded"]))

    edges = [c for c in connections if active(c)]
    kinds = {n["node_id"]: n["kind"] for n in inputs["nodes"]}
    policy = inputs["policy"]
    rows = []
    for source in sorted(n for n, k in kinds.items() if k == "source"):
        sets = {}
        stack = [(source, (source,), frozenset())]
        while stack:
            node, path, used = stack.pop()
            if kinds[node] == "sink":
                sets.setdefault(node, set()).add(used)
                continue
            for c in edges:
                if c["from_node"] == node and c["to_node"] not in path:
                    extra = {c["event_id"]} if c["event_id"] else set()
                    stack.append((c["to_node"], path + (c["to_node"],), used | extra))
        for sink in inputs["sinks"]:
            terms = sets.get(sink["sink_id"], set())
            minimal = [t for t in terms if not any(o < t for o in terms)]
            band = {}
            for b in ("low", "nominal", "high"):
                total = 0.0
                for r in range(1, len(minimal) + 1):
                    for combo in combinations(minimal, r):
                        joint = frozenset().union(*combo)
                        prob = 1.0
                        for name in joint:
                            prob *= q[name][b]
                        total += (-1) ** (r + 1) * prob
                band[b] = total
            high = sink["pressure_mpa"] >= policy["high_pressure_mpa"]
            sour = sink["h2s_mole_fraction"] >= policy["sour_h2s_mole_fraction"]
            weight = (policy[f"{sink['fluid']}_weight"] * (policy["high_pressure_multiplier"] if high else 1)
                      * (policy["sour_multiplier"] if sour else 1))
            rows.append({"source_id": source, "sink_id": sink["sink_id"], "severity_weight": weight,
                         "consequence_class": f"{'HP' if high else 'LP'}_{'SOUR' if sour else 'SWEET'}_{sink['fluid'].upper()}",
                         "probability": band, "risk": {b: v * weight for b, v in band.items()},
                         "path_event_sets": sorted(sorted(t) for t in minimal),
                         "known_failed": any(events[n]["known_failed"] for t in minimal for n in t)})
    return sorted(rows, key=lambda r: (-r["risk"]["nominal"], r["source_id"], r["sink_id"]))


def assert_leak_oracle(data):
    lp = data["leak_path"]
    for case in lp["cases"]:
        exp = hand_leak(lp["inputs"], case)
        assert [(r["source_id"], r["sink_id"]) for r in case["rows"]] == [
            (r["source_id"], r["sink_id"]) for r in exp], case["case"]
        for got, e in zip(case["rows"], exp, strict=True):
            assert got["consequence_class"] == e["consequence_class"]
            assert got["severity_weight"] == e["severity_weight"]
            assert sorted(sorted(p["event_ids"]) for p in got["paths"]) == e["path_event_sets"]
            for b in ("low", "nominal", "high"):
                assert got["probability"][b] == pytest.approx(e["probability"][b], rel=1e-12), (case["case"], b)
                assert got["risk"][b] == pytest.approx(e["risk"][b], rel=1e-12), (case["case"], b)
            assert ("known_failed_event" in got["flags"]) is e["known_failed"]
    by_case = {c["case"]: c for c in lp["cases"]}
    # Worked example by hand (section 5): surface = DHSV.MV or PKR.AV or DHSV.TUB.AV.
    surface, aquifer = by_case["base"]["rows"]
    assert (surface["sink_id"], aquifer["sink_id"]) == ("surface", "aquifer")
    assert surface["probability"]["nominal"] == pytest.approx(0.00029533604753867557, rel=1e-12)
    assert surface["risk"]["nominal"] == pytest.approx(0.004430040713080134, rel=1e-12)
    assert aquifer["probability"]["nominal"] == pytest.approx(4.9992476121582595e-05, rel=1e-12)
    assert aquifer["risk"]["nominal"] == pytest.approx(0.0014997742836474778, rel=1e-12)
    open_mv = {r["sink_id"]: r for r in by_case["master_valve_open"]["rows"]}["surface"]
    assert open_mv["probability"]["nominal"] == pytest.approx(0.010031040125830578, rel=1e-12)
    assert lp["refusals"]["common_cause_pair"].startswith("ValueError: dependent common-cause events")
    assert lp["refusals"]["rare_event_limit"].startswith("ValueError: lambda*tau exceeds")


def test_committed_leak_path_matches_hand_calculation():
    assert_leak_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_leak_path_matches_hand_calculation():
    assert_leak_oracle(builder().calculate())


def test_wrong_leak_path_value_fails_oracle():
    data = builder().calculate()
    data["leak_path"]["cases"][0]["rows"][0]["probability"]["nominal"] *= 1.001
    with pytest.raises(AssertionError):
        assert_leak_oracle(data)


def test_report_records_revision_e_leak_path():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    for marker in ("<td>E</td>", "Table 15.", "Table 16.", "rank_leak_paths", "F7, open"):
        assert marker in page


def test_report_names_exact_pfd_and_source_status():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "q = 1 − (1 − exp(−x))/x" in page
    assert "NUREG-0492" in page and "attribution assumed pending verification" in page


def test_report_limits_rate_cutoff_to_unfailed_events():
    report = builder()
    case = next(c for c in report.LEAK_CASES if c["case"] == "dhsv_known_failed")
    case["event_overrides"]["DHSV"]["proof_test_interval_h"] = 10000.0  # λ_high τ = 0.4
    cases = report.calculate()["leak_path"]["cases"]
    failed = next(c for c in cases if c["case"] == case["case"])
    assert failed["rows"][0]["probability"]["nominal"] == pytest.approx(0.019928319783491924)
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "λ_high·τ above 0.1 for unfailed events" in page
    assert "Known-failed events use q = 1" in page


def test_report_scopes_synchronized_test_factor():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "exact under independent random proof-test phases" in page
    assert "unfailed events tested together at a common interval" in page


@pytest.mark.parametrize("blank", ["", "   "])
def test_blank_output_refused_before_path_conversion(tmp_path, monkeypatch, blank):
    monkeypatch.chdir(tmp_path)
    monkeypatch.setattr("sys.argv", [str(SCRIPT), "--output-dir", blank])
    with pytest.raises(SystemExit) as exc:
        builder().main()
    assert exc.value.code == 2
    assert not list(tmp_path.iterdir())


def test_build_protects_unrelated_files_before_any_writes(tmp_path):
    module = builder()
    readme = tmp_path / "README.md"
    readme.write_text("unrelated")
    with pytest.raises(FileExistsError):
        module.build(tmp_path)
    assert readme.read_text() == "unrelated"
    assert list(tmp_path.iterdir()) == [readme]


def test_rebuild_preserves_local_edits(tmp_path):
    module = builder()
    module.build(tmp_path)
    module.build(tmp_path)
    readme = tmp_path / "README.md"
    readme.write_text("local edits")
    with pytest.raises(FileExistsError):
        module.build(tmp_path)
    assert readme.read_text() == "local edits"


@pytest.mark.parametrize("edit", ["notes", "schema", "source", "artifact", "whitespace"])
def test_rebuild_refuses_manifest_edits_before_writing(tmp_path, edit):
    module = builder()
    module.build(tmp_path)
    path = tmp_path / "manifest.json"
    manifest = json.loads(path.read_bytes())
    if edit == "notes":
        manifest["review_notes"] = "local change"
    elif edit == "schema":
        manifest["schema_version"] = True
    elif edit == "source":
        manifest["sources"][module.SOURCES[0]] = "0" * 64
    elif edit == "artifact":
        manifest["artifacts"]["extra"] = "0" * 64
    path.write_bytes(module.json_text(manifest).encode() + (b" " if edit == "whitespace" else b""))
    before = {name: (tmp_path / name).read_bytes() for name in ARTIFACTS}
    module.README += "Updated build instructions."
    with pytest.raises(FileExistsError):
        module.build(tmp_path)
    assert {name: (tmp_path / name).read_bytes() for name in ARTIFACTS} == before


def test_report_distinguishes_coordinates_and_pressure_units():
    from digitalmodel.well.barriers import (
        CementBondCriteria, PressureTestCriteria, assess_cement_bond, assess_pressure_test,
    )

    assert assess_pressure_test([-5, 25], [5000, 4964], PressureTestCriteria(4900, 30, 50, "H")).passes
    criteria = CementBondCriteria(.8, 10, "H")
    assert assess_cement_bond([0, 10], [.8, .8], criteria).passes
    with pytest.raises(ValueError, match="depths_md"):
        assess_cement_bond([-5, 5], [.8, .8], criteria)
    module = builder()
    html = module.render(module.calculate())
    assert "Times may be negative" in html
    assert "Measured depths must be nonnegative" in html
    assert "hold duration in minutes" in html


def test_report_distinguishes_direct_bond_index_comparison():
    from digitalmodel.well.barriers import CementBondCriteria, assess_cement_bond

    criteria = CementBondCriteria(.8, 10, "H")
    for index, length in ((.7 + .1, 0), (.8, 12)):
        result = assess_cement_bond([2010, 2022], [.8, index], criteria)
        assert result.longest_bonded_length == length
    module = builder()
    assert "Bond indices are compared directly" in module.render(module.calculate())


def test_log_table_excludes_index_rounded_up_for_display():
    report = builder()
    report.INPUTS["cement_bond"]["bond_index"][1] = 0.7 + 0.1
    data = report.calculate()
    assert data["bond_worked"]["total_bonded_length"] == 16
    assert "<td>2002.0</td><td>0.80</td><td>no</td>" in report.render(data)


def test_report_marks_exact_pfd_as_assumption_and_derivation():
    # After-merge read of #9142, point 3: reference C is not cited for the
    # exact expression; the exponential model is [A] and the average derived.
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    sentence = next(s for s in page.split(". ") if "q = 1 − (1 − exp(−x))/x" in s)
    assert "C]" not in sentence and "a derivation [S, H]" in sentence
    assert "probability 1 − exp(−λt) [A]" in page
    assert "<li>[A] Assumption stated in the text" in page
    assert "the exact expression is not attributed to it [C]" in page
    assert "<td>I</td>" in page
