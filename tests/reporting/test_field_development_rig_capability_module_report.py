# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the rig capability report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_rig_capability_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_rig_capability"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# Rig-class values written out from RIG_CLASS_DEFAULTS: hookload [lbf], drawworks [HP],
# mud [psi], pad, walk speed [ft/hr], HT prior. All four have top drive, AC, automation,
# data interoperability and bi-fuel or grid power.
CLASSES = {
    "hp_flexrig": (750_000.0, 1_500.0, 7_500.0, "walking", 100.0, 0.5),
    "precision_st1500": (825_000.0, 1_500.0, 7_500.0, "walking", 100.0, 0.3),
    "pten_apex": (1_000_000.0, 1_500.0, 7_500.0, "walking", 100.0, 0.2),
    "nabors_pace_x800": (750_000.0, 1_500.0, 7_500.0, "skidding", 0.0, 0.2),
}
WEIGHTS = {"capability_margin": 0.25, "pad_mobility": 0.20, "automation_digital": 0.20,
           "power_emissions": 0.15, "ht_readiness": 0.20}
# (case, hookload gate [lbf], pad gate)
GATES = {"light_string": (750_000.0, "walking"), "heavy_string": (1_000_000.0, "walking"),
         "light_string_any_pad": (750_000.0, "any")}


def builder():
    spec = importlib.util.spec_from_file_location("field_development_rig_capability_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def hand(case, key):
    hook_gate, pad_gate = GATES[case]
    hook, hp, mud, pad, walk, ht = CLASSES[key]
    fails = []
    if hook < hook_gate:
        fails.append(f"hookload {hook:,.0f} < required {hook_gate:,.0f} lbf")
    if pad_gate != "any" and pad != pad_gate:
        fails.append(f"pad capability {pad} != {pad_gate}")
    if fails:
        return False, fails, 0.0, {}
    margin = sum(min(1.0, max(0.0, (v - g) / g / 0.5))
                 for v, g in ((hook, hook_gate), (hp, 1_500.0), (mud, 7_500.0))) / 3
    dims = {"capability_margin": round(margin, 4), "pad_mobility": round(min(1.0, walk / 100.0), 4),
            "automation_digital": 1.0, "power_emissions": 1.0, "ht_readiness": ht}
    unrounded = {**dims, "capability_margin": margin, "pad_mobility": min(1.0, walk / 100.0)}
    return True, [], round(sum(WEIGHTS[k] * v for k, v in unrounded.items()), 4), dims


def assert_oracle(data):
    for case, (hook_gate, pad_gate) in GATES.items():
        out = data["cases"][case]
        assert out["required_capability"]["min_hookload_lbf"] == hook_gate
        assert out["required_capability"]["min_mud_psi"] == 7_500.0
        assert out["required_capability"]["pad_capability"] == pad_gate
        rows = {r["rig_id"]: r for r in out["ranked_rigs"]}
        assert set(rows) == set(CLASSES)
        for key in CLASSES:
            qualified, fails, fit, dims = hand(case, key)
            row = rows[key]
            assert row["qualified"] is qualified, (case, key)
            assert row["fail_reasons"] == fails, (case, key)
            assert row["fit_score"] == pytest.approx(fit, abs=1e-12), (case, key)
            got = row["dimension_scores"]
            assert got == pytest.approx(dims, abs=1e-12), (case, key)
        fits = [r["fit_score"] for r in out["ranked_rigs"] if r["qualified"]]
        assert fits == sorted(fits, reverse=True)
        assert [r["rank"] for r in out["ranked_rigs"]] == (
            list(range(1, len(fits) + 1)) + [None] * (len(out["ranked_rigs"]) - len(fits)))
    # Numbers written out in the report.
    light = [(r["rig_id"], r["fit_score"]) for r in data["cases"]["light_string"]["ranked_rigs"]]
    assert light[:3] == [("hp_flexrig", 0.65), ("pten_apex", 0.6456), ("precision_st1500", 0.6267)]
    heavy = [r["rig_id"] for r in data["cases"]["heavy_string"]["ranked_rigs"] if r["qualified"]]
    assert heavy == ["pten_apex"]
    any_pad = {r["rig_id"]: r["fit_score"] for r in data["cases"]["light_string_any_pad"]["ranked_rigs"]}
    assert any_pad["nabors_pace_x800"] == 0.39
    for label in ("walk_speed_nan", "mud_psi_negative", "weight_nan", "source_unknown"):
        assert data["refused_inputs"][label].startswith("ValueError"), label
    assert "'hp_flexrg'" in data["refused_inputs"]["source_unknown"]


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_assumed_readiness_changes_light_string_winner():
    from digitalmodel.field_development.rig_capability import assess

    candidates = [{"id": key, "source": key, "overrides": {"ht_track_record": 0.2}}
                  for key in CLASSES]
    out = assess({"program": {"well_design": {"heaviest_string_lbf": 500_000}},
                  "candidate_rigs": candidates})
    # Common contribution 0.55 + 0.2 x 0.2, plus 0.25 times 2/9, 1/15 or zero.
    assert [(r["rig_id"], r["fit_score"]) for r in out["ranked_rigs"][:3]] == [
        ("pten_apex", 0.6456), ("precision_st1500", 0.6067), ("hp_flexrig", 0.59)]
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "assumed HT readiness" in page
    assert "optional 7,500 psi" in page
    assert "omnidirectional walking" in page
    assert "marketing-grade contractor figures" not in page


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["cases"]["light_string"]["ranked_rigs"][0]["fit_score"] = 0.66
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


def test_report_has_ten_sections_and_revision_table():
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    for k in range(1, 11):
        assert f'id="s{k}"' in text
    assert "Revision history" in text and "changes-panel" in text
    assert "<b>F4, fixed in revision B.</b>" in text and "<b>F4, open.</b>" not in text
