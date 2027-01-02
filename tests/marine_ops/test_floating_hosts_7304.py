"""Floating host catalogue (#7304): loader, value checks and neutral case matrix."""

from __future__ import annotations

import csv
import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import CatalogueValidationError
from digitalmodel.marine_ops.floating_hosts import expand_cases, load_hosts

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data" / "floating_hosts"
PARTICULARS = ROOT / "data" / "vessels" / "processed" / "particulars.csv"
FIELDS = {"loa_m": "loa", "beam_m": "beam", "depth_m": "depth", "draft_m": "draft",
          "displacement_t": "displacement"}

# Parametric sea states for the matrix test only; values from Allen et al. (2020),
# NREL/TP-5000-76773, Table 12 (DLC 1.1 and 6.1), as held in
# digitalmodel.floating_wind.platform_cases.DEFAULT_SEA_STATES.
SEA_STATES = [
    {"name": "s1", "hs_m": 1.84, "tp_s": 7.44, "gamma": 1.0,
     "source": "Allen et al. (2020), NREL/TP-5000-76773, Table 12, DLC 1.1"},
    {"name": "s2", "hs_m": 10.7, "tp_s": 14.2, "gamma": 2.75,
     "source": "Allen et al. (2020), NREL/TP-5000-76773, Table 12, DLC 6.1"},
]


@pytest.fixture(scope="module")
def hosts():
    return load_hosts(DATA)


def test_spot_values_match_cited_records(hosts):
    rows = {row["id"]: row for row in hosts}
    terra = rows["terra_nova_fpso"]["principal_dimensions"]
    # Wikipedia, Terra Nova FPSO, accessed 2026-06-18 (data/vessels record).
    assert terra["loa_m"] == 292.2
    assert terra["beam_m"] == 45.5
    # The 27.94 m printed there is the infobox height, not a depth (#7304 re-read).
    assert terra["depth_m"] is None
    assert terra["displacement_t"] == 193000.0
    assert terra["draft_m"] is None
    # Wikipedia, Thunder Horse PDQ, accessed 2026-06-18.
    assert rows["thunder_horse_pdq"]["principal_dimensions"]["draft_m"] == 30.0
    assert rows["thunder_horse_pdq"]["principal_dimensions"]["beam_m"] == 112.0
    assert rows["thunder_horse_pdq"]["host_type"] == "semi-submersible"


def test_every_value_equals_the_vessel_record(hosts):
    records = {row["vessel_id"]: row for row in csv.DictReader(PARTICULARS.open(encoding="utf-8"))}
    for host in hosts:
        record = records[host["vessel_record"]]
        for field, column in FIELDS.items():
            expected = float(record[column]) if record[column] else None
            assert host["principal_dimensions"][field] == expected, (host["id"], field)
            assert (expected is None) == (field in host["gaps"]), (host["id"], field)


def test_rows_resolve_citations_and_state_gaps(hosts):
    assert len(hosts) == 9
    for host in hosts:
        assert host["citations"] and all(c["url"].startswith("https://") for c in host["citations"])
        assert host["fairlead_positions"] is None and "fairlead_positions" in host["gaps"]
        assert host["rao_set"] is None and "rao_set" in host["gaps"]
    data = json.loads((DATA / "data.json").read_text(encoding="utf-8"))
    assert {gap["host_type"] for gap in data["coverage_gaps"]} == {"spar", "tlp"}


def _copy(tmp_path: Path) -> Path:
    target = tmp_path / "floating_hosts"
    shutil.copytree(DATA, target)
    return target


def test_loader_refuses_unresolved_citation(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["citation_ids"] = ["missing"]
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="unresolved"):
        load_hosts(target)


def test_loader_refuses_value_without_gap_entry(tmp_path):
    target = _copy(tmp_path)
    data = json.loads((target / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["gaps"].remove("draft_m")
    (target / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="gaps"):
        load_hosts(target)


def test_parametric_matrix_case_count(hosts):
    chosen = [row for row in hosts if row["id"] in {"searose_fpso", "yavuz_drillship"}]
    cases = expand_cases(chosen, water_depths_m=[500.0, 1500.0, 2500.0], sea_states=SEA_STATES)
    assert len(cases) == 2 * 3 * 2 == 12
    assert len({case["case_id"] for case in cases}) == 12
    first = cases[0]
    assert first["case_id"] == "searose_fpso_wd500_s1"
    assert first["geometry"]["draft_m"] == 18.043
    assert first["environment"]["water_depth_m"] == 500.0
    assert first["environment"]["waves"]["hs_m"] == 1.84
    assert first["soil"]["status"] == "not established"
    assert first["geometry"]["fairlead_positions"] == "not established"


def test_matrix_refuses_bad_inputs(hosts):
    with pytest.raises(ValueError, match="water_depths_m"):
        expand_cases(hosts[:1], water_depths_m=[], sea_states=SEA_STATES)
    with pytest.raises(ValueError, match="source"):
        expand_cases(hosts[:1], water_depths_m=[500.0], sea_states=[{"name": "x", "hs_m": 1.0,
                                                                    "tp_s": 8.0, "gamma": 1.0}])
    thunder = [row for row in hosts if row["id"] == "thunder_horse_pdq"]
    with pytest.raises(ValueError, match="draft"):
        expand_cases(thunder, water_depths_m=[25.0], sea_states=SEA_STATES)


def test_no_case_when_draft_is_unknown(hosts):
    for row in hosts:
        if row["id"] in {"drill_gustoprd12000_1", "terra_nova_fpso"}:
            with pytest.raises(ValueError, match="draft_m not established"):
                expand_cases([row], water_depths_m=[500], sea_states=SEA_STATES)


def test_assumed_draft_cannot_override_a_gap(hosts):
    row = next(r for r in hosts if r["id"] == "drill_gustoprd12000_1")
    changed = {**row, "principal_dimensions": {**row["principal_dimensions"], "draft_m": 9.91}}
    with pytest.raises(ValueError, match="draft_m not established"):
        expand_cases([changed], water_depths_m=[500], sea_states=SEA_STATES)


def test_depth_must_exceed_draft(hosts):
    # SeaRose, Wikipedia rev 1383170018, infobox draught. Assumed depths.
    row = next(r for r in hosts if r["id"] == "searose_fpso")
    with pytest.raises(ValueError, match="does not exceed"):
        expand_cases([row], water_depths_m=[18.043], sea_states=SEA_STATES)
    case, = expand_cases([row], water_depths_m=[20], sea_states=SEA_STATES[:1])
    assert case["environment"]["water_depth_m"] - case["geometry"]["draft_m"] == pytest.approx(1.957)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, "10", 0, -1, 10**400])
def test_matrix_refuses_invalid_numbers(hosts, bad):
    row = next(r for r in hosts if r["id"] == "searose_fpso")
    for field in ("draft_m", "loa_m", "beam_m"):
        changed = {**row, "principal_dimensions": {**row["principal_dimensions"], field: bad}}
        with pytest.raises(ValueError, match=field):
            expand_cases([changed], water_depths_m=[500], sea_states=SEA_STATES)
    with pytest.raises(ValueError, match="water_depths_m"):
        expand_cases([row], water_depths_m=[bad], sea_states=SEA_STATES)
    for field in ("hs_m", "tp_s", "gamma"):
        with pytest.raises(ValueError, match=field):
            expand_cases([row], water_depths_m=[500], sea_states=[{**SEA_STATES[0], field: bad}])
