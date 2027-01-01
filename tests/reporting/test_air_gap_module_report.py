# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Hand checks and delivery integrity of the air-gap capability page (#3443).

Expected values are the hand calculations H1 to H4 of the report, section 5,
never builder output. H1 to H3 repeat the synthetic case of
docs/domains/asset-integrity/air-gap-method.md; H4 is the invented platform.
"""
import copy
import hashlib
import importlib.util
import json
import subprocess
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_air_gap_module_report.py"
REPORT = ROOT / "docs/reports/modules/air_gap"
EXACT = {"rel": 1e-12, "abs": 1e-12}


def builder():
    spec = importlib.util.spec_from_file_location("air_gap_report", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def assert_hand_values(data):
    # H1: clearance = 5 - S, margin = 4 - S; equality at 2002 meets the minimum.
    s = data["sampled"]
    for label, S in (("2000", 0.0), ("2001", 2.0), ("2002", 4.0), ("2003", 5.0)):
        assert s[label]["clearance_m"] == pytest.approx(5.0 - S, **EXACT), label
        assert s[label]["margin_m"] == pytest.approx(4.0 - S, **EXACT), label
    assert [s[k]["meets"] for k in ("2000", "2001", "2002", "2003")] == [True, True, True, False]
    assert data["first_sampled_breach"] == 2003
    # H2: h = 2 m, A = 60 m2, F = 0.5 x 1025 x 2 x 16 x 60 N at 4 m; capped at 1.5 m.
    u, c = data["wave_in_deck"]["uncapped"], data["wave_in_deck"]["capped"]
    assert u["inundation_m"] == pytest.approx(2.0, **EXACT)
    assert u["area_m2"] == pytest.approx(60.0, **EXACT)
    assert u["force_kN"] == pytest.approx(984.0, **EXACT)
    assert u["force_elevation_m"] == pytest.approx(4.0, **EXACT)
    assert c["area_m2"] == pytest.approx(45.0, **EXACT)
    assert c["force_kN"] == pytest.approx(738.0, **EXACT)
    assert c["force_elevation_m"] == pytest.approx(3.75, **EXACT)
    assert u["screening_only"] is True and c["screening_only"] is True
    # H3: required lift = max shortfall S - 4 through the target label.
    r = data["remediation"]
    assert r["2002"]["required_lift_m"] == 0.0 and r["2002"]["governing_label"] is None
    assert r["2003"]["required_lift_m"] == pytest.approx(1.0, **EXACT)
    assert r["2003"]["governing_label"] == 2003
    assert r["2004"]["required_lift_m"] == pytest.approx(2.5, **EXACT)
    assert r["2004"]["governing_label"] == 2004
    assert r["2002"]["options"] == {"continue": True, "raise_topside": True, "decommission": None}
    assert r["2004"]["options"] == {"continue": False, "raise_topside": None, "decommission": None}
    assert all(row["decision"].startswith("not established") for row in r.values())
    assert data["raise_sufficient_at_capacity_m"] == {"2": False, "2.5": True}
    # H4: invented platform, clearance = 3.5 - S, lift 2.2 m, 2296 kN at 14.15 m.
    ex = data["example_platform"]
    subsidence = {"1995": 0.0, "2000": 0.4, "2005": 1.0, "2010": 1.6, "2015": 2.3,
                  "2020": 2.9, "2025": 3.6, "2030": 4.2}
    assert set(ex["clearance_m"]) == set(subsidence)
    for label, S in subsidence.items():
        assert ex["clearance_m"][label] == pytest.approx(3.5 - S, **EXACT), label
        assert ex["margin_m"][label] == pytest.approx(2.0 - S, **EXACT), label
    assert ex["margin_m"]["2015"] == pytest.approx(-0.3, **EXACT)
    assert ex["first_sampled_breach"] == 2015
    assert ex["required_lift_m"] == pytest.approx(2.2, **EXACT)
    assert ex["governing_label"] == 2030
    assert ex["options"] == {"continue": False, "raise_topside": True, "decommission": None}
    w = ex["wave_in_deck"]
    assert w["inundation_m"] == pytest.approx(0.7, **EXACT)
    assert w["area_m2"] == pytest.approx(28.0, **EXACT)
    assert w["force_kN"] == pytest.approx(2296.0, **EXACT)
    assert w["force_elevation_m"] == pytest.approx(14.15, **EXACT)


def test_public_functions_match_hand_values(tmp_path):
    assert_hand_values(builder().calculate(tmp_path / "calc"))


def test_delivered_results_match_hand_values():
    assert_hand_values(json.loads((REPORT / "results.json").read_text(encoding="utf-8")))


def test_regenerated_wrong_value_fails_hand_checks(tmp_path, monkeypatch):
    module = builder()
    original = module.calculate

    def wrong(scratch):
        data = copy.deepcopy(original(scratch))
        data["example_platform"]["wave_in_deck"]["force_kN"] = 2295.0
        return data

    monkeypatch.setattr(module, "calculate", wrong)
    module.build(tmp_path / "scratch", tmp_path / "out")
    with pytest.raises(AssertionError):
        assert_hand_values(json.loads((tmp_path / "out/results.json").read_text(encoding="utf-8")))


def test_scratch_inside_checkout_is_refused():
    with pytest.raises(ValueError, match="outside the checkout"):
        builder().calculate(ROOT / "scratch-in-checkout")


def test_delivery_rebuilds_byte_identical_with_valid_links(tmp_path):
    module = builder()
    module.kit.check_delivery(module.SPEC, module.build, tmp_path)


def test_page_states_the_open_items_of_the_issue():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    limits = page.split('<h2 id="s8">', 1)[1].split('<h2 id="s9">', 1)[0]
    assert "C17.6.2" in limits and "not established" in limits
    assert "constant-rate subsidence forecast" in limits


def test_page_states_the_2015_margin_by_hand():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    steps = page.split('<h2 id="s5">', 1)[1].split('<h2 id="s6">', 1)[0]
    assert "margin −0.3 m" in steps and "−0.8" not in steps


def test_sources_match_the_reviewed_revision():
    # Pin the example input checks and their tests independently of the rebuild.
    # The test file also includes revision A's correction to the 2015 margin.
    updated = {
        "src/digitalmodel/asset_integrity/air_gap_example.py":
            "df1d469626d41b5505c674da9ad355412dfee9413cb82c8a32ef15e66202c342",
        "tests/asset_integrity/test_air_gap_example_platform.py":
            "a53e7ef30867e391bcd824c5be2aebca1d375c67e8b0e1bff1e6a30fb1317986",
    }
    module = builder()
    manifest = json.loads((REPORT / "manifest.json").read_text(encoding="utf-8"))
    for path, digest in updated.items():
        assert manifest["sources"][path] == digest, path
    revision = manifest["reviewed_source_revision"]
    assert revision == module.SPEC.reviewed_revision
    if subprocess.run(["git", "-C", str(ROOT), "cat-file", "-e", f"{revision}^{{commit}}"],
                      capture_output=True).returncode:
        pytest.skip(f"{revision} is not in this checkout")
    changed = set()
    for path in module.SPEC.sources:
        shown = subprocess.run(["git", "-C", str(ROOT), "show", f"{revision}:{path}"], capture_output=True)
        assert shown.returncode == 0, path
        if hashlib.sha256(shown.stdout).hexdigest() != manifest["sources"][path]:
            changed.add(path)
    assert changed == set(updated)
