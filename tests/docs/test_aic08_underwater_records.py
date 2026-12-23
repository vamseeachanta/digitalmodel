"""Offline checks for the AIC-08 underwater data-centre records (#5855)."""

import re
from pathlib import Path

import pytest
import yaml

ROOT = Path(__file__).resolve().parents[2]
DOC_DIR = ROOT / "docs/research/ai-compute-infrastructure"
STEM = "aic-08-underwater-subsea-data-centres"
RHO, G = 1025.0, 9.81  # seawater density and gravity used in the note


@pytest.fixture(scope="module")
def files():
    rec = yaml.safe_load((DOC_DIR / f"{STEM}.records.yaml").read_text("utf-8"))
    src = yaml.safe_load((DOC_DIR / f"{STEM}.sources.yaml").read_text("utf-8"))
    note = (DOC_DIR / f"{STEM}.md").read_text("utf-8")
    projects = {p["id"]: p for p in rec["projects"]}
    costs = {c["id"]: c for c in rec["cost_claims"]}
    return projects, costs, src, note


def test_every_cited_source_resolves(files):
    projects, costs, src, note = files
    ids = [s["id"] for s in src["sources"]]
    assert len(ids) == len(set(ids))
    cited = set(re.findall(r"\[(U\d+)\]", note))
    for row in list(projects.values()) + list(costs.values()):
        cited.update(row["sources"])
    assert cited <= set(ids)


def test_it_loads_are_not_mixed_with_supply_or_cumulative_targets(files):
    projects, _, _, _ = files
    # P11: 20 kW is the solar array, not an IT load.
    assert projects["P11"]["it_power_kw"] is None
    assert projects["P11"]["solar_array_kw"] == 20
    # P02 and P10 keep their stated bases, not IT load.
    assert projects["P02"]["it_power_kw"] is None
    assert projects["P02"]["electrical_power_consumption_kw"] == 240
    assert projects["P10"]["it_power_kw"] is None
    assert projects["P10"]["capsule_capacity_kw"] == 500
    # P05 is the cumulative 24 MW target; P04 + P05 must not sum to 26.3 MW.
    p04, p05 = projects["P04"], projects["P05"]
    assert p05["it_power_kw"] is None
    assert p05["cumulative_target_kw"] == 24000
    assert p05["increment_kw"] == p05["cumulative_target_kw"] - p04["it_power_kw"]
    it_sum = sum(p.get("it_power_kw") or 0 for p in projects.values())
    assert it_sum == 2300


def test_lingang_immersion_uses_site_depth_not_cylinder_height(files):
    projects, _, _, note = files
    p04 = projects["P04"]
    assert p04["depth_m"] == 6
    immersion = p04["depth_m"] - p04["cylinder_base_above_seabed_m"]
    assert immersion == pytest.approx(p04["immersion_at_msl_m"])
    p = RHO * G * immersion
    hoop = p * 14000 / (2 * 20) / 1e6
    assert p / 1e3 == pytest.approx(37.20, abs=0.01)
    assert hoop == pytest.approx(13.02, abs=0.01)
    assert "13.02 MPa" in note
    assert "take the base at 17 m" not in note


def test_cost_labels(files):
    _, costs, _, note = files
    assert "baseline" in costs["C04"]["item"]
    lo, hi = 1600 / 7.1846 / 24, 1600 / 6.6667 / 24
    assert lo / 17.6 == pytest.approx(0.527, abs=0.001)
    assert hi / 17.6 == pytest.approx(0.568, abs=0.001)
    assert "close to the USD 17.6" not in note
