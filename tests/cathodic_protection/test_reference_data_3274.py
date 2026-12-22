# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""Regenerate the published-jacket reference-data JSON from its config (#3274)."""

from copy import deepcopy
import json
from pathlib import Path
import re

import pytest
from digitalmodel.cathodic_protection.reference_data import build_reference, main

ROOT = Path(__file__).resolve().parents[2]
CONFIG = ROOT / "tests/fixtures/cathodic_protection/workflow_inputs/published_jacket_reference.yml"
COMMITTED = ROOT / "docs/domains/cathodic_protection/data/reference/published_jacket_84m_case_a.json"


@pytest.fixture(scope="module")
def committed():
    return json.loads(COMMITTED.read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def regenerated(committed):
    # The producing commit is an explicit input: the committed file names the
    # commit it was generated at, and the regeneration reuses it, so every
    # other field is compared exactly.
    return build_reference(CONFIG, commit=committed["producing_commit"])


def test_committed_json_is_regenerated_from_config(committed, regenerated):
    assert regenerated == committed
    assert re.fullmatch(r"[0-9a-f]{40}", committed["producing_commit"])


def test_identity_standard_and_source(regenerated):
    assert regenerated["run_id"] == "cp-b401-2021-published-jacket-84m-case-a"
    assert regenerated["case"] == "A"
    assert regenerated["standard"] == {"name": "DNV-RP-B401", "edition": "2021",
                                       "label": "DNV-RP-B401 (May 2021)"}
    assert regenerated["producing_tool"] == "digitalmodel.cathodic_protection.reference_data"
    source = regenerated["source"]
    assert "DOI 10.26855/ea.2023.06.017" in source["title"]
    assert source["read_on"] == "2026-10-13"
    assert source["locator"] == "p. 242, Tables 1–2"


def test_inputs_carry_units(regenerated):
    inputs = {row["name"]: row for row in regenerated["inputs"]}
    assert inputs["design_life"] == {"name": "design_life", "value": 25.0, "unit": "yr"}
    assert inputs["seawater_temperature"]["value"] == 10.0
    assert inputs["seawater_temperature"]["unit"] == "degC"
    assert inputs["seawater_resistivity"]["value"] == 0.22
    assert inputs["seawater_resistivity"]["unit"] == "ohm.m"
    assert inputs["installed_anode_count"]["value"] == 569
    assert inputs["anode_net_mass"]["value"] == 323.4
    assert inputs["anode_net_mass"]["unit"] == "kg"
    assert inputs["connected_current_allowance"]["value"] == 18.0
    assert inputs["connected_current_allowance"]["unit"] == "A"
    zones = {row["name"]: row for row in regenerated["inputs"] if row["name"].startswith("area:")}
    assert zones["area:lower-bare-seawater"]["value"] == 15737
    assert zones["area:lower-bare-seawater"]["unit"] == "m2"
    for row in regenerated["inputs"] + regenerated["outputs"]:
        assert row["unit"], row


def test_current_demands_against_published(regenerated):
    """Case A demands against the paper's printed values (p. 242, Section 2).

    Hand calculation, sum(area x density) + 9 wells x 2 A, in amperes:
      initial 6.529 + 559.020 + 1888.440 + 216.296 + 18 = 2688.285
      mean   13.058 + 260.876 +  944.220 + 216.296 + 18 = 1452.450
      final  26.116 + 372.680 + 1258.960 + 216.296 + 18 = 1892.052
    Differences against the printed 2688.3 / 1452.5 / 1892.1 A:
      -0.015 A (-0.015 / 2688.3 = -0.001 %), -0.050 A (-0.003 %),
      -0.048 A (-0.003 %). The paper prints 0.1 A, so half a printed digit,
      0.05 A, is the agreement criterion; all three pass.
    """
    rows = {row["quantity"]: row for row in regenerated["outputs"]}
    expected = {
        "initial_demand": (2688.285, 2688.3, -0.015, -0.001),
        "mean_demand": (1452.45, 1452.5, -0.05, -0.003),
        "final_demand": (1892.052, 1892.1, -0.048, -0.003),
    }
    for quantity, (value, published, diff, pct) in expected.items():
        row = rows[quantity]
        assert row["unit"] == "A"
        assert row["value"] == pytest.approx(value, abs=0.0005)
        assert row["published"] == published
        assert row["difference"] == pytest.approx(diff, abs=0.0005)
        assert row["difference_percent"] == pytest.approx(pct, abs=0.0005)
        assert row["check_status"] == "PASS"
        assert "0.05 A" in row["criterion"]


def test_anode_count_against_published(regenerated):
    """575 anodes by initial output against the 569 printed and installed.

    Initial output 4.6773 A per anode: 2688.285 / 4.6773 = 574.75, rounded up
    575. Difference 575 - 569 = +6 anodes; 6 / 569 x 100 = +1.054 %.
    The installed 569 is below 575, so the initial-output check fails.
    """
    row = {row["quantity"]: row for row in regenerated["outputs"]}["count_by_initial_current"]
    assert row["value"] == 575
    assert row["published"] == 569
    assert row["difference"] == 6
    assert row["difference_percent"] == pytest.approx(1.054, abs=0.0005)
    assert row["unit"] == "-"
    assert row["check_status"] == "FAIL"
    assert "[4.8.4]" in row["criterion"]


def test_deepest_potentials_at_518_days(regenerated):
    """The two deepest day-518 potentials against the -0.800 V criterion.

    -84.1 m: -0.650 - (-0.800) = +0.150 V, more positive, FAIL.
    -70.5 m: -0.700 - (-0.800) = +0.100 V, more positive, FAIL.
    """
    rows = regenerated["potentials"]
    assert [row["elevation_m"] for row in rows] == [-84.1, -70.5]
    assert [row["potential_V"] for row in rows] == [-0.65, -0.7]
    assert [row["margin_V"] for row in rows] == pytest.approx([0.15, 0.1], abs=0.0005)
    for row in rows:
        assert row["elapsed_days"] == 518
        assert row["criterion_V"] == -0.8
        assert row["unit"] == "V vs Ag/AgCl"
        assert row["approximate"] is True
        assert row["check_status"] == "FAIL"
        assert "previous project experience" in row["criterion"]


def test_engine_result_is_reported_not_changed(regenerated):
    status = regenerated["engine_status"]
    assert status["result"] == "FAIL"
    assert status["governing_case"] == "final"
    assert status["recommended_anode_count"] == 595


def test_cli_writes_the_same_json(tmp_path, committed, regenerated):
    out = tmp_path / "reference.json"
    assert main([str(CONFIG), "--output", str(out), "--commit", committed["producing_commit"]]) == 0
    assert json.loads(out.read_text(encoding="utf-8")) == regenerated


@pytest.mark.parametrize("key", ["run_id", "base_input", "demand_targets", "count_target", "monitoring"])
def test_missing_config_entries_fail_closed(tmp_path, key):
    import yaml

    spec = yaml.safe_load(CONFIG.read_text(encoding="utf-8"))
    bad = deepcopy(spec)
    del bad[key]
    if key != "base_input":
        bad["base_input"] = str(CONFIG.parent / spec["base_input"])
    path = tmp_path / "reference.yml"
    path.write_text(yaml.safe_dump(bad), encoding="utf-8")
    with pytest.raises(ValueError):
        build_reference(path, commit="0" * 40)


def test_missing_monitoring_level_fails_closed(tmp_path):
    import yaml

    spec = yaml.safe_load(CONFIG.read_text(encoding="utf-8"))
    spec["monitoring"]["elapsed_days"] = 999
    spec["base_input"] = str(CONFIG.parent / spec["base_input"])
    path = tmp_path / "reference.yml"
    path.write_text(yaml.safe_dump(spec), encoding="utf-8")
    with pytest.raises(ValueError, match="monitoring"):
        build_reference(path, commit="0" * 40)
