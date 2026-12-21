"""Evidence coverage and an independent quantity-times-rate cost check."""

import copy
import json
from pathlib import Path

import pytest
import yaml

from digitalmodel.wind_energy.evidence import input_evidence, numeric_inputs


def evidence_config():
    path = (Path(__file__).resolve().parents[2] / "src/digitalmodel/base_configs/modules"
            / "wind_energy/fixed_bottom_reference.yml")
    cfg = yaml.safe_load(path.read_text(encoding="utf-8"))
    cfg["installation"]["crews"] = cfg["cost_bases"]["quantities"]["installation"]["crews"]
    return cfg


def test_every_numeric_input_has_an_explicit_evidence_status():
    cfg = evidence_config()
    q = {"vessel_days": {"example": 2}, "crew_lines": [{"hours": 3, "usd": 4}]}
    rows = {row["input"]: row for row in input_evidence(cfg, q)}
    for section in ("rates", "installation", "foundation", "site", "farm"):
        for path, _ in numeric_inputs(cfg[section], section):
            assert path in rows
    assert rows["quantities.crew_lines[0].hours"]["status"] == "not established"
    assert rows["rates.rate_year_factor"]["status"] == "not established"
    assert all(row.get("source") or row.get("gap") for row in rows.values())


def test_changed_input_cannot_inherit_the_reference_citation():
    cfg = evidence_config()
    path = "installation.crews.port.hours_per_year"
    rows = {r["input"]: r for r in input_evidence(cfg, {})}
    assert rows[path]["status"] == "public source cited"
    cfg = copy.deepcopy(cfg)
    cfg["installation"]["crews"]["port"]["hours_per_year"] = 2000
    rows = {r["input"]: r for r in input_evidence(cfg, {})}
    assert rows[path]["status"] == "not established"


def test_port_crew_cost_hand_check_without_republishing_a_rate():
    from digitalmodel.wind_energy.costing import crew_costs
    from digitalmodel.wind_energy.workflow import apply_cost_basis, load_config

    c = apply_cost_basis(load_config(), "quantities")["installation"]["crews"]
    # BLS May 2023 OEWS footnote (2), cited in the case: 2,080 h/full-time year.
    # Case headcount is not established for this site. Hand check for one year:
    # 25 persons * 2,080 h = 52,000 person-hours; cost / case rate = 52,000 h.
    line = next(x for x in crew_costs(c, programme_days=365, export_circuits=3)
                if x["line"] == "Port crew")
    assert line["hours"] == 52000
    assert line["usd"] / c["labour_usd_per_hour"] == pytest.approx(52000)


def test_stored_quantity_share_matches_rerun_with_evidence():
    from digitalmodel.wind_energy.workflow import load_config, run

    path = Path(__file__).resolve().parents[2] / "examples/wind_energy/fixed_bottom_quantities_results.json"
    stored = json.loads(path.read_text(encoding="utf-8"))
    result = run(load_config(), cost_basis="quantities")
    assert stored["cost"]["bottom_up_share"] == pytest.approx(result["cost"]["bottom_up_share"])
    assert result["cost"]["bottom_up_share"] > 0.29
    rows = result["cost"]["input_evidence"]
    assert rows
    assert all("value" not in row for row in rows)


def test_switches_are_not_quantities():
    assert list(numeric_inputs({"enabled": True, "n": 2})) == [("n", 2)]
