# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand-calculation oracle and delivery-integrity checks for the HP-MODU supply report (#7104)."""

import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_field_development_hp_modu_supply_module_report.py"
REPORT = ROOT / "docs/reports/modules/field_development_hp_modu_supply"
ARTIFACTS = ("index.html", "results.json", "changes.json", "README.md", "manifest.json")
# Synthetic inputs written out independently of the builder.
RIGS = {"10000": 5, "15000": 3, "20000": 1}
DEMAND = {"10000": [500.0, 600.0, 700.0], "15000": [300.0, 380.0, 420.0], "20000": [100.0, 150.0, 180.0]}
YEARS = [2027, 2028, 2029]


def builder():
    spec = importlib.util.spec_from_file_location("field_development_hp_modu_supply_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def at_or_above(by_class, psi):
    return [sum(by_class[k][i] for k in by_class if int(k) >= int(psi)) for i in range(3)]


def assert_oracle(data):
    per_rig = (365.0 - 15.0) * 0.8 * 0.5
    assert per_rig == 140.0
    class_days = {k: [n * per_rig] * 3 for k, n in RIGS.items()}
    for k in RIGS:
        assert data["rig_days_by_class"][k] == pytest.approx(class_days[k], rel=1e-12)
        supply = at_or_above(class_days, k)
        demand = at_or_above(DEMAND, k)
        assert data["supply_at_or_above"][k] == pytest.approx(supply, rel=1e-12)
        assert data["demand_at_or_above"][k] == pytest.approx(demand, rel=1e-12)
        short = [max(0.0, d - s) for d, s in zip(demand, supply)]
        first = next((y for y, x in zip(YEARS, short) if x > 0), None)
        cross = data["crossover"][k]
        assert cross["year"] == first, k
        assert cross["shortfall_rig_days"] == pytest.approx(short, abs=1e-9)
        assert cross["wells_deferred"] == pytest.approx([x / 20.0 for x in short], abs=1e-9)
    assert [data["crossover"][k]["year"] for k in ("10000", "15000", "20000")] == [2029, 2029, 2028]
    assert data["class_alone_15000"]["year"] is None
    assert {(r["utilization"], r["year"]) for r in data["sweep"]} == {(0.8, 2027), (0.9, None)}
    assert data["equality_band"]["year"] == 2028
    assert data["equality_band"]["shortfall_rig_days"][0] == 0.0


def test_committed_results_match_hand_calculation():
    assert_oracle(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_api_replay_matches_hand_calculation():
    assert_oracle(builder().calculate())


def test_wrong_value_fails_oracle():
    data = builder().calculate()
    data["crossover"]["15000"]["year"] = None  # the class-alone answer
    with pytest.raises(AssertionError):
        assert_oracle(data)


def test_rebuild_is_byte_identical(tmp_path):
    builder().build(tmp_path)
    for name in ARTIFACTS:
        assert (tmp_path / name).read_bytes() == (REPORT / name).read_bytes(), name


def test_rebuild_uses_original_style_sources(tmp_path):
    # The embedded CSS omits brand comments and the rest of the layout page.
    originals = {
        "docs/api/_assets/brand.css": "a3d37e4e0461834c487833a3531f7e480e6248f001795e578601f812defc223a",
        "docs/api/cfd/turbulent-flat-plate-verification.html": (
            "bc8a4e0dbb12054424a29533beae7f3b5d66935fb98dff120e7ef83a06429e25"
        ),
    }
    builder().build(tmp_path)
    sources = json.loads((tmp_path / "manifest.json").read_bytes())["sources"]
    page = (tmp_path / "index.html").read_text(encoding="utf-8")
    for path, digest in originals.items():
        assert hashlib.sha256((ROOT / path).read_bytes()).hexdigest() == digest, path
        assert sources[path] == digest, path
        assert digest in page, path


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


def test_worked_allocation_respects_rig_ratings():
    data = builder().calculate()
    eligible = data["rig_days_by_class"]["20000"][-1]
    demand = DEMAND["20000"][-1]
    served = min(eligible, demand)
    remaining = data["supply_at_or_above"]["15000"][-1] - served
    assert remaining == DEMAND["15000"][-1]
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert f"20,000 psi wells receive {served:g} of the {demand:g} rig-days requested" in text
    assert f"{demand - served:g} rig-days unmet" in text
    assert f"remaining {remaining:g} rig-days cover all 15,000 psi demand" in text


def test_scenario_source_requirements():
    from digitalmodel.field_development.hp_modu_supply import run_scenario

    scenario = dict(builder().SCENARIO, days_per_year=365, rig_days_per_well=10)
    assert run_scenario(scenario)[20000].wells_deferred[-1] == 4
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert (
        "requires a source for each fleet count series, utilization, "
        "intervention share and any supplied mob/demob days"
    ) in text
    assert "Years, demand, days per year and rig-days per well take plain numbers" in text


def test_equality_rule_excludes_absolute_tolerance():
    from digitalmodel.field_development.hp_modu_supply import demand_crossover

    result = demand_crossover([2027, 2028], [1, 1], [1, 1 + 1e-8])
    assert result.year == 2028
    text = (REPORT / "index.html").read_text(encoding="utf-8")
    assert "np.isclose(demand, supply, rtol=1e-9, atol=0.0)" in text
