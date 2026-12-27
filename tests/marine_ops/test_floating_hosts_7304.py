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


# --- After-merge read of #7433 -------------------------------------------------

import datetime

import numpy as np

VESSELS_RAW = ROOT / "data" / "vessels" / "raw" / "floating__particulars.json"
# The offshore_assets drilling_rigs.csv was withdrawn from the public worldenergydata
# tree (now a stub: "held privately pending redistribution-terms review"), so no
# held value may rest on it.
WITHDRAWN = "worldenergydata/blob/main/data/modules/offshore_assets/curated/drilling_rigs.csv"


def _searose(hosts):
    return [row for row in hosts if row["id"] == "searose_fpso"]


BSEE_790AA = "https://www.bsee.gov/sites/bsee.gov/files/research-reports/790aa.pdf"


def test_prd12000_draft_is_held_from_bsee_not_the_withdrawn_dataset(hosts):
    # BSEE 790aa (1 Oct 2018), App. A 1.1.2, p. A-4: Noble Bully I, Gusto MSC PRD12,000,
    # "Draft (Operating/Transit): 10 meters (33 feet / 33 feet)".
    row = next(r for r in hosts if r["id"] == "drill_gustoprd12000_1")
    assert row["principal_dimensions"]["draft_m"] == 10.0
    assert "draft_m" not in row["gaps"]
    assert any(c["url"] == BSEE_790AA and "draft_operating_m" in c["fields"]
               for c in row["citations"])
    assert all(WITHDRAWN not in c["url"] for host in hosts for c in host["citations"])
    raw = next(r for r in json.loads(VESSELS_RAW.read_text(encoding="utf-8"))["records"]
               if r.get("vessel_db_id") == "drill_gustoprd12000_1")
    assert raw["fields"]["draft_operating_m"] == 10.0
    assert any(c["url"] == BSEE_790AA and c["fields"] == ["draft_operating_m"]
               for c in raw["citations"])
    assert all(WITHDRAWN not in c["url"] for c in raw["citations"])


@pytest.mark.parametrize("depth", [8.0, 9.91, 10.0, 1e-300])
def test_prd12000_refuses_a_depth_not_above_its_draft(hosts, depth):
    row = [r for r in hosts if r["id"] == "drill_gustoprd12000_1"]
    with pytest.raises(ValueError, match="draft"):
        expand_cases(row, water_depths_m=[depth], sea_states=SEA_STATES[:1])


def test_prd12000_accepts_a_depth_just_above_its_draft(hosts):
    row = [r for r in hosts if r["id"] == "drill_gustoprd12000_1"]
    cases = expand_cases(row, water_depths_m=[np.nextafter(10.0, 11.0), np.int32(11)],
                         sea_states=SEA_STATES[:1])
    assert [c["case_id"] for c in cases] == ["drill_gustoprd12000_1_wd10p000000000000002_s1",
                                             "drill_gustoprd12000_1_wd11_s1"]


def test_case_ids_keep_every_digit_of_the_depth(hosts):
    cases = expand_cases(_searose(hosts), water_depths_m=[1234.567, 1234.568],
                         sea_states=SEA_STATES[:1])
    assert [c["case_id"] for c in cases] == ["searose_fpso_wd1234p567_s1",
                                             "searose_fpso_wd1234p568_s1"]
    big = expand_cases(_searose(hosts), water_depths_m=[1e6, 1500.5, 500.0],
                       sea_states=SEA_STATES[:1])
    assert [c["case_id"] for c in big] == ["searose_fpso_wd1000000_s1",
                                           "searose_fpso_wd1500p5_s1", "searose_fpso_wd500_s1"]


def test_matrix_refuses_duplicate_case_ids(hosts):
    with pytest.raises(ValueError, match="case_id"):
        expand_cases(_searose(hosts) * 2, water_depths_m=[500.0], sea_states=SEA_STATES[:1])


def test_matrix_accepts_numpy_integer_depths(hosts):
    cases = expand_cases(_searose(hosts), water_depths_m=np.array([500, 1500], dtype=np.int64),
                         sea_states=SEA_STATES[:1])
    assert [c["environment"]["water_depth_m"] for c in cases] == [500.0, 1500.0]
    assert all(type(c["environment"]["water_depth_m"]) is float for c in cases)


@pytest.mark.parametrize("bad", [
    True, np.bool_(True), None, float("nan"), float("inf"), 0.0, -1.0, "500", " 5e2",
    complex(500, 0), np.timedelta64(500, "s"), np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=500), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_matrix_refuses_bad_depth(hosts, bad):
    with pytest.raises((TypeError, ValueError)):
        expand_cases(_searose(hosts), water_depths_m=[500.0, bad], sea_states=SEA_STATES[:1])


def test_matrix_refuses_bad_depth_arrays(hosts):
    for bad in (np.ma.array([500.0, 900.0], mask=[False, True]), np.array([True, False]),
                np.array([500, 900], dtype="timedelta64[s]"), np.array([[500.0, 900.0]]),
                np.array(["500", "900"]), np.array([500.0, np.nan]), 500.0, "500"):
        with pytest.raises((TypeError, ValueError)):
            expand_cases(_searose(hosts), water_depths_m=bad, sea_states=SEA_STATES[:1])


@pytest.mark.parametrize("key", ["hs_m", "tp_s", "gamma"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), None, float("nan"), 0.0, "1.5",
                                 complex(1, 0), np.timedelta64(1, "s"), np.ma.masked, "missing"])
def test_matrix_refuses_bad_sea_state_value(hosts, key, bad):
    state = dict(SEA_STATES[0])
    if bad == "missing":
        del state[key]
    else:
        state[key] = bad
    with pytest.raises((TypeError, ValueError)):
        expand_cases(_searose(hosts), water_depths_m=[500.0], sea_states=[state])


@pytest.mark.parametrize("name", [None, "", " ", "a b", "s/1", 1, True, "missing"])
def test_matrix_refuses_bad_sea_state_name(hosts, name):
    state = dict(SEA_STATES[0])
    if name == "missing":
        del state["name"]
    else:
        state["name"] = name
    with pytest.raises((TypeError, ValueError)):
        expand_cases(_searose(hosts), water_depths_m=[500.0], sea_states=[state])


def test_matrix_refuses_malformed_rows(hosts):
    good = _searose(hosts)[0]
    no_dims = {k: v for k, v in good.items() if k != "principal_dimensions"}
    bad_draft = {**good, "principal_dimensions": {**good["principal_dimensions"],
                                                  "draft_m": float("nan")}}
    bool_draft = {**good, "principal_dimensions": {**good["principal_dimensions"],
                                                   "draft_m": True}}
    for rows in ([no_dims], [bad_draft], [bool_draft], [{**good, "id": ""}], ["row"], None):
        with pytest.raises((TypeError, ValueError)):
            expand_cases(rows, water_depths_m=[500.0], sea_states=SEA_STATES[:1])
