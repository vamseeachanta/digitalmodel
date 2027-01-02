"""Offline validation of the issue research-note transcription."""

from copy import deepcopy
from datetime import date
import math
from pathlib import Path
import re
from urllib.parse import urlparse

import numpy as np
import pytest
import yaml

from digitalmodel.common.validate import finite, in_range, positive

DATA_PATH = (
    Path(__file__).resolve().parents[2]
    / "data/drilling_rigs/udw_rig_fleet_external.yml"
)
RIG_FIELDS = {
    "name", "owner_manager", "rig_type", "design_as_published",
    "year_entered_service", "water_depth_designed_ft",
    "water_depth_outfitted_ft", "drilling_depth_ft", "bop_stacks",
    "hookload_short_tons", "generation", "other_items",
}
CONTRACT_FIELDS = {
    "rig", "customer", "location", "status", "start", "end",
    "dayrate_usd", "source_keys", "as_published_on", "footnote_1",
}
FLEET_ROW_FIELDS = {
    "segment", "quarter_ended", "utilization_pct",
    "average_daily_revenue_usd", "revenue_efficiency_pct",
}
NOBLE_ROW_FIELDS = {
    "segment", "quarter_ended", "average_rig_utilization_pct",
    "operating_days", "average_dayrate_usd",
}
SEADRILL_ROW_FIELDS = {
    "quarter_ended", "average_rigs_on_contract",
    "average_contractual_dayrate_usd_thousands", "economic_utilization_pct",
}
FLOATER_ROW_FIELDS = {"rig", "rig_type", "design", "year_delivered", "section"}
FLOATER_OPTIONAL = {"stacked_location", "status_as_published"}
FLOATER_SECTIONS = {
    "Drillships": "drillship", "Stacked": "drillship",
    "Semisubmersible": "semisubmersible",
}


def iso_date(value):
    assert isinstance(value, str) and re.fullmatch(r"\d{4}-\d{2}-\d{2}", value)
    date.fromisoformat(value)


def positive_integer(value):
    assert type(value) is int and value > 0


def validate_value(value, sources):
    assert isinstance(value, dict) and "value" in value
    assert set(value) <= {
        "value", "unit", "source_key", "source_keys", "as_published_on",
        "as_published", "note", "sic", "status",
    }
    assert value.get("source_key") in sources
    for key in value.get("source_keys", []):
        assert key in sources
    if value["source_key"] == "S5":
        published = value["as_published_on"]
        assert published == "undated" or published.startswith("file dated "), \
            "shared-source field requires a per-rig document date"
        if published != "undated":
            iso_date(published.removeprefix("file dated "))
    else:
        assert value["as_published_on"] == sources[value["source_key"]]["published"]
    assert not {"not_verified", "not_verified_ref", "unverified_ref"} & value.keys()


def validate_shared_source_dates(rig, source):
    fields = [value for value in rig.values()
              if isinstance(value, dict) and value.get("source_key") == source["key"]]
    for value in fields:
        validate_value(value, {source["key"]: source})
    dates = {value["as_published_on"] for value in fields}
    assert len(dates) == 1, "shared-source dates differ within rig"
    published = dates.pop()
    name = rig["name"]["value"]
    dated_sheets = dict(re.findall(
        r"(\w+) (?:file dated )?(\d{4}-\d{2}-\d{2})", source["published"]
    ))
    rig_date = dated_sheets.get(name.removeprefix("Deepwater "))
    expected = f"file dated {rig_date}" if rig_date else "undated"
    assert published == expected, "document date belongs to another rig"
    if rig_date:
        assert rig_date in source["published"]
    assert rig.get("source_date_remark") == source["published"], \
        "source_date_remark must preserve the shared-source published text"


def validate_rigs(rigs, sources):
    assert len(rigs) == 9
    names = [rig["name"]["value"] for rig in rigs]
    assert len(set(names)) == 9
    high_pressure = set()
    for rig in rigs:
        shared = [value for value in rig.values()
                  if isinstance(value, dict) and value.get("source_key") == "S5"]
        expected_fields = RIG_FIELDS | {"source_date_remark"} if shared else RIG_FIELDS
        assert set(rig) == expected_fields
        assert rig["generation"] is None
        for field, value in rig.items():
            if field not in {"generation", "source_date_remark"}:
                validate_value(value, sources)
        if shared:
            validate_shared_source_dates(rig, sources["S5"])
        # #7667 after-merge read: a .nan or .inf here reached the rig rows
        # (drilling_riser rig interface). drilling_depth_ft may be null.
        for field in ("water_depth_designed_ft", "water_depth_outfitted_ft",
                      "hookload_short_tons"):
            positive(field, rig[field]["value"])
        for stack in rig["bop_stacks"]["value"]:
            assert set(stack) == {"rating_psi", "rams", "count", "maker"}
            for field in ("rating_psi", "rams", "count"):
                positive_integer(stack[field])
            assert stack["maker"] is None or isinstance(stack["maker"], str)
            if stack["rating_psi"] == 20000:
                high_pressure.add(rig["name"]["value"])
    assert high_pressure == {"Deepwater Titan", "Deepwater Atlas"}


def validate_contract(row, sources, rig_names):
    assert CONTRACT_FIELDS <= row.keys()
    assert set(row) <= CONTRACT_FIELDS | {"previous_report"}
    assert row["rig"] in rig_names
    keys = row["source_keys"]
    assert keys and len(keys) == len(set(keys))
    assert all(key in sources for key in keys)
    iso_date(row["as_published_on"])
    assert row["as_published_on"] == sources[keys[0]]["published"]
    assert type(row["footnote_1"]) is bool
    dayrate = row["dayrate_usd"]
    if dayrate is None:
        assert row["status"] == "Idle"
        assert row["rig"] == "Deepwater Proteus"
        assert keys == ["S2"] and row["start"] == "Apr-26"
        assert row["customer"] is None and row["end"] is None
    elif dayrate != "not_disclosed":
        positive_integer(dayrate)
    if "previous_report" in row:
        previous = row["previous_report"]
        assert previous["source_key"] in keys
        iso_date(previous["as_published_on"])
        assert previous["as_published_on"] == sources[previous["source_key"]]["published"]


def validate_fleet_statistics(block, sources):
    """Contractor-reported fleet statistics: one source, three quarter columns."""
    assert set(block) == {
        "source_key", "as_published_on", "checked", "scope", "definitions", "rows",
    }
    assert block["source_key"] in sources
    assert block["as_published_on"] == sources[block["source_key"]]["published"]
    iso_date(block["checked"])
    assert "not a market-wide figure" in block["scope"]
    assert set(block["definitions"]) == {
        "utilization_pct", "average_daily_revenue_usd", "revenue_efficiency_pct",
    }
    quarters = []
    for row in block["rows"]:
        assert set(row) == FLEET_ROW_FIELDS
        assert row["segment"] == "Ultra-deepwater floaters"
        iso_date(row["quarter_ended"])
        quarters.append(row["quarter_ended"])
        for field in ("utilization_pct", "revenue_efficiency_pct"):
            in_range(field, row[field], 0, 100)
        positive("average_daily_revenue_usd", row["average_daily_revenue_usd"])
    assert quarters == ["2026-06-30", "2026-03-31", "2025-06-30"]


def validate_other_contractor_floaters(block, sources):
    """S7 Valaris floater rows: rig, design and year as printed, no ratings."""
    assert set(block) == {
        "contractor", "source_key", "as_published_on", "checked", "page",
        "scope", "rows",
    }
    assert block["contractor"] == "Valaris"
    assert block["source_key"] == "S7"
    assert block["source_key"] in sources
    assert "Valaris" in sources["S7"]["title"]
    assert block["as_published_on"] == sources[block["source_key"]]["published"]
    iso_date(block["checked"])
    positive("page", block["page"])
    positive_integer(block["page"])
    assert block["page"] == 3
    assert "not a census" in block["scope"]
    report_year = date.fromisoformat(block["as_published_on"]).year
    names = []
    for row in block["rows"]:
        assert FLOATER_ROW_FIELDS <= set(row) <= FLOATER_ROW_FIELDS | FLOATER_OPTIONAL
        assert isinstance(row["rig"], str) and row["rig"].startswith("VALARIS ")
        assert isinstance(row["design"], str) and row["design"].strip()
        assert FLOATER_SECTIONS[row["section"]] == row["rig_type"]
        for key in FLOATER_OPTIONAL & row.keys():
            assert isinstance(row[key], str) and row[key].strip(), key
        year = row["year_delivered"]
        assert isinstance(year, (int, np.integer)) and not isinstance(year, bool)
        in_range("year_delivered", year, 1950, report_year)
        if row["section"] == "Drillships":
            assert "stacked_location" not in row
        else:
            assert "stacked_location" in row
        names.append(row["rig"])
    assert len(names) == len(set(names)) == 14


S7_MONTHS = ("Jan", "Feb", "Mar", "Apr", "May", "Jun",
             "Jul", "Aug", "Sep", "Oct", "Nov", "Dec")
S7_CONTRACT_FIELDS = {"rig", "location", "start", "end", "dayrate_usd"}


def s7_month(value):
    """S7 prints contract months as 'Mon YY'; YY is read as 20YY."""
    assert isinstance(value, str)
    match = re.fullmatch(r"([A-Z][a-z]{2}) (\d{2})", value)
    assert match and match[1] in S7_MONTHS, value
    return 2000 + int(match[2]), S7_MONTHS.index(match[1]) + 1


def validate_other_contractor_contracts(block, sources, drillships):
    """S7 Valaris floater contract rows; blank day rates are not_disclosed."""
    assert set(block) == {
        "contractor", "source_key", "as_published_on", "checked", "page",
        "scope", "rows",
    }
    assert block["contractor"] == "Valaris" and block["source_key"] == "S7"
    assert block["as_published_on"] == sources["S7"]["published"]
    iso_date(block["as_published_on"])
    iso_date(block["checked"])
    positive_integer(block["page"])
    assert block["page"] == 3
    assert "not a census" in block["scope"]
    assert len(block["rows"]) == 16
    for row in block["rows"]:
        assert S7_CONTRACT_FIELDS <= set(row) <= S7_CONTRACT_FIELDS | {"letter_of_award"}
        assert row["rig"] in drillships
        assert isinstance(row["location"], str) and row["location"].strip()
        assert s7_month(row["start"]) <= s7_month(row["end"])
        if "letter_of_award" in row:
            assert row["letter_of_award"] is True
        dayrate = row["dayrate_usd"]
        if not (isinstance(dayrate, str) and dayrate == "not_disclosed"):
            assert isinstance(dayrate, (int, np.integer)) and not isinstance(
                dayrate, (bool, np.bool_))
            positive("dayrate_usd", dayrate)


def whole_number(name, value):
    """A count or dollar figure printed as a whole number; bool and float refused."""
    assert isinstance(value, (int, np.integer)) and not isinstance(value, (bool, np.bool_)), name
    positive(name, value)


def validate_noble_statistics(block, sources):
    """S9 Noble Operational Information, Floaters rows, three quarter columns."""
    assert set(block) == {
        "contractor", "source_key", "as_published_on", "checked", "scope",
        "definitions", "rows",
    }
    assert block["contractor"] == "Noble" and block["source_key"] == "S9"
    assert "Noble" in sources["S9"]["title"]
    assert block["as_published_on"] == sources["S9"]["published"]
    iso_date(block["checked"])
    assert sources["S9"]["checked"] == block["checked"]
    assert "not a market-wide figure" in block["scope"]
    assert set(block["definitions"]) == {
        "average_rig_utilization_pct", "operating_days", "average_dayrate_usd",
    }
    quarters = []
    for row in block["rows"]:
        assert set(row) == NOBLE_ROW_FIELDS
        assert row["segment"] == "Floaters"
        iso_date(row["quarter_ended"])
        quarters.append(row["quarter_ended"])
        utilization = row["average_rig_utilization_pct"]
        assert not isinstance(utilization, (bool, np.bool_))
        in_range("average_rig_utilization_pct", utilization, 0, 100)
        whole_number("operating_days", row["operating_days"])
        whole_number("average_dayrate_usd", row["average_dayrate_usd"])
    assert quarters == ["2026-09-30", "2025-09-30", "2026-06-30"]


def validate_seadrill_statistics(block, sources):
    """S10 Seadrill Appendix II, Contract Revenues Supporting Information, two quarters."""
    assert set(block) == {
        "contractor", "source_key", "as_published_on", "checked", "scope",
        "definitions", "rows",
    }
    assert block["contractor"] == "Seadrill" and block["source_key"] == "S10"
    assert "Seadrill" in sources["S10"]["title"]
    assert block["as_published_on"] == sources["S10"]["published"]
    iso_date(block["checked"])
    assert sources["S10"]["checked"] == block["checked"]
    assert "not a market-wide figure" in block["scope"]
    assert "Sonadrill" in block["scope"]
    assert set(block["definitions"]) == SEADRILL_ROW_FIELDS - {"quarter_ended"}
    quarters = []
    for row in block["rows"]:
        assert set(row) == SEADRILL_ROW_FIELDS
        iso_date(row["quarter_ended"])
        quarters.append(row["quarter_ended"])
        whole_number("average_rigs_on_contract", row["average_rigs_on_contract"])
        whole_number("average_contractual_dayrate_usd_thousands",
                     row["average_contractual_dayrate_usd_thousands"])
        utilization = row["economic_utilization_pct"]
        assert not isinstance(utilization, (bool, np.bool_))
        utilization = finite("economic_utilization_pct", utilization)
        for edge in (0.0, 100.0):  # a value on an edge counts as on it
            if math.isclose(utilization, edge, rel_tol=1e-9, abs_tol=1e-12):
                utilization = edge
        in_range("economic_utilization_pct", utilization, 0, 100)
    assert quarters == ["2026-09-30", "2026-06-30"]


NOBLE_FLOATER_FIELDS = {
    "rig", "rig_type", "section", "make", "year_built", "water_depth_rating_ft",
    "drilling_depth_capacity_ft", "location", "status",
}
NOBLE_SECTIONS = {"Drillships": "drillship", "Semisubmersibles": "semisubmersible"}
NOBLE_STATUSES = {"Active", "Available", "Held for sale"}


def printed_text(name, value):
    assert isinstance(value, str) and value.strip() == value and value, name


def validate_noble_floaters(block, sources):
    """S11 Noble 10-K fleet table, floater rows; no BOP rating is printed."""
    assert set(block) == {
        "contractor", "source_key", "as_published_on", "table_as_of", "checked",
        "page", "scope", "definitions", "rows",
    }
    assert block["contractor"] == "Noble" and block["source_key"] == "S11"
    assert "Noble" in sources["S11"]["title"]
    assert block["as_published_on"] == sources["S11"]["published"]
    iso_date(block["table_as_of"])
    iso_date(block["checked"])
    assert sources["S11"]["checked"] == block["checked"]
    positive_integer(block["page"])
    assert block["page"] == 9
    assert "not a census" in block["scope"]
    assert set(block["definitions"]) == {
        "water_depth_rating_ft", "drilling_depth_capacity_ft", "status"}
    report_year = date.fromisoformat(block["as_published_on"]).year
    names, counts = [], {"Drillships": 0, "Semisubmersibles": 0}
    for row in block["rows"]:
        assert set(row) == NOBLE_FLOATER_FIELDS
        for field in ("rig", "make", "location"):
            printed_text(field, row[field])
        assert row["rig"].startswith(("Noble ", "Ocean "))
        assert NOBLE_SECTIONS.get(row["section"]) == row["rig_type"]
        assert row["status"] in NOBLE_STATUSES
        printed_text("year_built", row["year_built"])
        match = re.fullmatch(r"(\d{4})(?:/(\d{4}))?", row["year_built"])
        assert match, row["year_built"]
        years = [int(y) for y in match.groups() if y]
        for year in years:
            in_range("year_built", year, 1950, report_year)
        assert years == sorted(set(years))
        for field in ("water_depth_rating_ft", "drilling_depth_capacity_ft"):
            whole_number(field, row[field])
        counts[row["section"]] += 1
        names.append(row["rig"])
    assert len(names) == len(set(names))
    assert counts == {"Drillships": 17, "Semisubmersibles": 8}


def validate_data(data):
    assert list(data)[:5] == [
        "schema_version", "data_class", "source_of_entries", "checked", "limits",
    ]
    assert data["data_class"] == "REAL-EXTERNAL"
    assert data["source_of_entries"] == "research note on the issue"
    assert data["checked"] == "2026-10-11"
    limits = "\n".join(data["limits"])
    assert "Other contractors: zero verified rig rows in the research note." in limits
    assert '"Only two 20K rigs worldwide" is not proven by this note' in limits
    assert "Semisubmersibles: zero verified rows in the research note." in limits
    assert "other_contractor_floaters" in limits
    statements = "\n".join(item["statement"] for item in data["not_verified"])
    assert "Semisubmersibles: zero verified rows in the research note." in statements
    assert "Other contractors: zero verified rig rows in the research note." in statements
    assert "so the note reports no rig row from them" in statements
    assert statements.count("S7 was read again on 2026-12-25 for other_contractor_floaters") == 2
    assert "zero verified rows." not in statements
    assert "zero verified rig rows." not in statements
    assert "so no rig row is reported" not in statements
    assert "must not be read as a census" in limits
    assert "no trend or forecast is implied" in limits
    keys = [source["key"] for source in data["sources"]]
    assert keys == [f"S{i}" for i in range(1, 12)]
    sources = {source["key"]: source for source in data["sources"]}
    for source in sources.values():
        parsed = urlparse(source["url"])
        assert parsed.scheme in {"http", "https"} and parsed.netloc
        assert not re.search(r"\s", source["url"])
        if source["key"] == "S8":
            assert source["checked"] == data["fleet_operating_statistics"]["checked"]
        elif source["key"] not in {"S9", "S10", "S11"}:
            assert source["checked"] == data["checked"]
    validate_fleet_statistics(data["fleet_operating_statistics"], sources)
    validate_noble_statistics(data["other_contractor_operating_statistics"], sources)
    validate_seadrill_statistics(
        data["other_contractor_contract_revenue_statistics"], sources)
    validate_rigs(data["rigs"], sources)
    validate_noble_floaters(data["noble_floaters"], sources)
    validate_other_contractor_floaters(data["other_contractor_floaters"], sources)
    drillships = {row["rig"] for row in data["other_contractor_floaters"]["rows"]
                  if row["section"] == "Drillships"}
    validate_other_contractor_contracts(
        data["other_contractor_contracts"], sources, drillships)
    assert len(data["contracts"]) == 18
    names = {rig["name"]["value"] for rig in data["rigs"]}
    for row in data["contracts"]:
        validate_contract(row, sources, names)
    generation = [item for item in data["not_verified"]
                  if item["status"] == "secondary_unverified"]
    assert len(generation) == 1
    assert all(word in generation[0]["statement"] for word in (
        '"8th generation"', '"7th generation"', "Atlas", "Titan",
    ))
    assert all(item["status"] in {"unverified", "secondary_unverified"}
               for item in data["not_verified"])
    assert all(set(item) == {"statement", "status"} for item in data["not_verified"])
    for item in data["secondary_reports"] + data["narrative_items"]:
        assert item["source_key"] in sources


@pytest.fixture
def data():
    return yaml.safe_load(DATA_PATH.read_text(encoding="utf-8"))


def test_research_note_dataset(data):
    validate_data(data)


@pytest.mark.parametrize("defect", ["missing_source", "malformed_date"])
def test_invalid_contract_rejected(data, defect):
    broken = deepcopy(data)
    row = broken["contracts"][0]
    if defect == "missing_source":
        row.pop("source_keys")
    else:
        row["as_published_on"] = "2026-99-05"
    with pytest.raises((AssertionError, ValueError)):
        validate_data(broken)


@pytest.mark.parametrize("defect", ["unknown_rig_source", "generation", "well_link"])
def test_unsourced_rig_or_contract_link_rejected(data, defect):
    broken = deepcopy(data)
    if defect == "unknown_rig_source":
        broken["rigs"][0]["bop_stacks"]["source_key"] = "unknown"
    elif defect == "generation":
        broken["rigs"][0]["generation"] = "8th generation"
    else:
        broken["contracts"][0]["well"] = "unverified"
    with pytest.raises(AssertionError):
        validate_data(broken)


@pytest.mark.parametrize("rig_index", range(2, 9))
def test_sister_rig_document_dates(data, rig_index):
    source = next(source for source in data["sources"] if source["key"] == "S5")
    validate_shared_source_dates(data["rigs"][rig_index], source)


@pytest.mark.parametrize("defect", [
    "combined_remark", "another_rig_date", "dated_rig_undated",
    "inconsistent_dates", "missing_remark", "altered_remark",
])
def test_invalid_sister_rig_document_dates_rejected(data, defect):
    rig = deepcopy(next(rig for rig in data["rigs"]
                        if rig["name"]["value"] == "Deepwater Conqueror"))
    source = next(source for source in data["sources"] if source["key"] == "S5")
    if defect in {"combined_remark", "another_rig_date", "dated_rig_undated"}:
        invictus_date = re.search(r"Invictus (\d{4}-\d{2}-\d{2})",
                                 source["published"])[1]
        published = {
            "combined_remark": source["published"],
            "another_rig_date": f"file dated {invictus_date}",
            "dated_rig_undated": "undated",
        }[defect]
        for value in rig.values():
            if isinstance(value, dict) and value.get("source_key") == "S5":
                value["as_published_on"] = published
    elif defect == "inconsistent_dates":
        rig["owner_manager"]["as_published_on"] = "undated"
    elif defect == "missing_remark":
        rig.pop("source_date_remark", None)
    else:
        rig["source_date_remark"] = "undated"
    with pytest.raises(AssertionError):
        validate_shared_source_dates(rig, source)


def test_fleet_statistics_values(data):
    rows = {row["quarter_ended"]: row for row in data["fleet_operating_statistics"]["rows"]}
    assert rows["2026-06-30"]["utilization_pct"] == 72.6
    assert rows["2026-06-30"]["average_daily_revenue_usd"] == 455500
    assert rows["2026-06-30"]["revenue_efficiency_pct"] == 95.7
    assert rows["2026-03-31"]["utilization_pct"] == 82.1
    assert rows["2025-06-30"]["average_daily_revenue_usd"] == 457200


@pytest.mark.parametrize("field, bad", [
    ("utilization_pct", float("nan")),
    ("utilization_pct", None),
    ("utilization_pct", True),
    ("utilization_pct", np.bool_(True)),
    ("utilization_pct", "72.6%"),
    ("utilization_pct", 172.6),
    ("utilization_pct", complex(72.6, 0)),
    ("revenue_efficiency_pct", -1.0),
    ("average_daily_revenue_usd", 0),
    ("average_daily_revenue_usd", np.int32(-455500)),
    ("average_daily_revenue_usd", float("inf")),
    ("quarter_ended", "2026-13-30"),
    ("segment", "Harsh environment floaters"),
])
def test_invalid_fleet_statistic_rejected(data, field, bad):
    broken = deepcopy(data)
    broken["fleet_operating_statistics"]["rows"][0][field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError)):
        validate_data(broken)


def test_fleet_statistic_accepts_numpy_scalars(data):
    block = deepcopy(data["fleet_operating_statistics"])
    block["rows"][0]["average_daily_revenue_usd"] = np.int32(455500)
    block["rows"][0]["utilization_pct"] = np.float64(72.6)
    sources = {source["key"]: source for source in data["sources"]}
    validate_fleet_statistics(block, sources)


@pytest.mark.parametrize("defect", ["missing_column", "unknown_source", "market_scope"])
def test_fleet_statistics_layout_rejected(data, defect):
    broken = deepcopy(data)
    block = broken["fleet_operating_statistics"]
    if defect == "missing_column":
        for row in block["rows"]:
            row.pop("utilization_pct")
    elif defect == "unknown_source":
        block["source_key"] = "S9"
    else:
        block["scope"] = "Market-wide utilization."
    with pytest.raises((AssertionError, KeyError)):
        validate_data(broken)


# Every S7 row as printed on page 3: rig -> (design, year delivered, section).
S7_FLOATER_ROWS = {
    "VALARIS DS-18": ("GustoMSC P10000", 2015, "Drillships"),
    "VALARIS DS-17": ("GustoMSC P10000", 2014, "Drillships"),
    "VALARIS DS-16": ("GustoMSC P10000", 2014, "Drillships"),
    "VALARIS DS-15": ("GustoMSC P10000", 2014, "Drillships"),
    "VALARIS DS-12": ("DSME 12000", 2013, "Drillships"),
    "VALARIS DS-10": ("Samsung GF12000", 2017, "Drillships"),
    "VALARIS DS-9": ("Samsung GF12000", 2015, "Drillships"),
    "VALARIS DS-8": ("Samsung GF12000", 2015, "Drillships"),
    "VALARIS DS-7": ("Samsung 96K", 2013, "Drillships"),
    "VALARIS DS-4": ("Samsung 96K", 2010, "Drillships"),
    "VALARIS DS-14": ("DSME 12000", 2023, "Stacked"),
    "VALARIS DS-13": ("DSME 12000", 2023, "Stacked"),
    "VALARIS DS-11": ("DSME 12000", 2013, "Stacked"),
    "VALARIS MS-1": ("F&G ExD Millennium, Moored", 2011, "Semisubmersible"),
}


def test_other_contractor_floater_values(data):
    block = data["other_contractor_floaters"]
    assert block["source_key"] == "S7"
    assert [
        (row["rig"], (row["design"], row["year_delivered"], row["section"]))
        for row in block["rows"]
    ] == list(S7_FLOATER_ROWS.items())
    rows = {row["rig"]: row for row in block["rows"]}
    assert [row["rig"] for row in block["rows"]][0] == "VALARIS DS-18"
    assert [row["rig"] for row in block["rows"]][-1] == "VALARIS MS-1"
    assert rows["VALARIS DS-18"] == {
        "rig": "VALARIS DS-18", "rig_type": "drillship",
        "design": "GustoMSC P10000", "year_delivered": 2015,
        "section": "Drillships",
    }
    assert rows["VALARIS DS-4"]["year_delivered"] == 2010
    assert rows["VALARIS DS-14"]["year_delivered"] == 2023
    assert rows["VALARIS DS-11"]["design"] == "DSME 12000"
    assert rows["VALARIS DS-15"]["status_as_published"] == (
        "Rig is warm stacked in Las Palmas, Spain")
    assert rows["VALARIS MS-1"] == {
        "rig": "VALARIS MS-1", "rig_type": "semisubmersible",
        "design": "F&G ExD Millennium, Moored", "year_delivered": 2011,
        "section": "Semisubmersible", "stacked_location": "Malaysia",
        "status_as_published": "Warm stacked",
    }
    sections = [row["section"] for row in block["rows"]]
    assert sections.count("Drillships") == 10
    assert sections.count("Stacked") == 3
    assert sections.count("Semisubmersible") == 1
    for row in block["rows"]:
        assert not {"bop_stacks", "water_depth_rated_ft", "generation"} & row.keys()


@pytest.mark.parametrize("field, bad", [
    ("year_delivered", float("nan")),
    ("year_delivered", None),
    ("year_delivered", True),
    ("year_delivered", np.bool_(True)),
    ("year_delivered", 2015.0),
    ("year_delivered", "2015"),
    ("year_delivered", complex(2015, 0)),
    ("year_delivered", 2027),
    ("year_delivered", np.int32(1949)),
    ("year_delivered", np.timedelta64(2015, "D")),
    ("year_delivered", np.datetime64("2015")),
    ("rig_type", "semisubmersible"),
    ("section", "Jackups"),
    ("rig", "DS-18"),
    ("design", ""),
    ("design", None),
])
def test_invalid_other_contractor_floater_rejected(data, field, bad):
    broken = deepcopy(data)
    broken["other_contractor_floaters"]["rows"][0][field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError, KeyError)):
        validate_data(broken)


BAD_TEXT = [float("nan"), np.nan, None, "", " ", 0, np.int32(3), True]


@pytest.mark.parametrize("bad", BAD_TEXT)
@pytest.mark.parametrize("rig, field", [
    ("VALARIS DS-15", "status_as_published"),
    ("VALARIS MS-1", "status_as_published"),
    ("VALARIS DS-18", "status_as_published"),
    ("VALARIS DS-14", "stacked_location"),
    ("VALARIS MS-1", "stacked_location"),
])
def test_floater_optional_text_rejected(data, rig, field, bad):
    broken = deepcopy(data)
    row = next(row for row in broken["other_contractor_floaters"]["rows"]
               if row["rig"] == rig)
    row[field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("bad", [
    float("nan"), np.nan, None, "", "3", 0, -3, 4, 3.5, 3.0, True, np.bool_(True),
    np.int32(3), np.timedelta64(3, "D"), complex(3, 0),
])
def test_floater_page_rejected(data, bad):
    broken = deepcopy(data)
    broken["other_contractor_floaters"]["page"] = bad
    with pytest.raises((AssertionError, ValueError, TypeError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("index, old, new", [
    (0, "Semisubmersibles: zero verified rows in the research note.",
     "Semisubmersibles: zero verified rows."),
    (1, "so the note reports no rig row from them",
     "so no rig row is reported from them"),
    (1, "S7 was read again on 2026-12-25 for other_contractor_floaters", "S7"),
])
def test_not_verified_floater_wording_pinned(data, index, old, new):
    broken = deepcopy(data)
    item = broken["not_verified"][index]
    assert old in item["statement"]
    item["statement"] = item["statement"].replace(old, new)
    with pytest.raises(AssertionError):
        validate_data(broken)


@pytest.mark.parametrize("year", [np.int32(2026), np.int64(1950), 2026])
def test_other_contractor_floater_year_edges_accepted(data, year):
    block = deepcopy(data["other_contractor_floaters"])
    block["rows"][0]["year_delivered"] = year
    sources = {source["key"]: source for source in data["sources"]}
    validate_other_contractor_floaters(block, sources)


@pytest.mark.parametrize("defect", [
    "missing_column", "unknown_source", "transocean_report_s1",
    "transocean_results_s8", "market_scope", "rating_added",
    "duplicate_rig", "stacked_without_location", "active_with_location",
])
def test_other_contractor_floater_layout_rejected(data, defect):
    broken = deepcopy(data)
    block = broken["other_contractor_floaters"]
    if defect == "missing_column":
        for row in block["rows"]:
            row.pop("design")
    elif defect == "unknown_source":
        block["source_key"] = "S9"
    elif defect == "transocean_report_s1":
        block["source_key"] = "S1"
    elif defect == "transocean_results_s8":
        block["source_key"] = "S8"
    elif defect == "market_scope":
        block["scope"] = "Market-wide census of floaters."
    elif defect == "rating_added":
        block["rows"][0]["bop_stacks"] = [{"rating_psi": 15000}]
    elif defect == "duplicate_rig":
        block["rows"][1]["rig"] = block["rows"][0]["rig"]
    elif defect == "stacked_without_location":
        block["rows"][-2].pop("stacked_location")
    else:
        block["rows"][0]["stacked_location"] = "Spain"
    with pytest.raises((AssertionError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("field", [
    "water_depth_designed_ft", "water_depth_outfitted_ft", "hookload_short_tons",
])
@pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0, True, "8,000"])
def test_non_finite_or_non_positive_rig_number_rejected(data, field, bad):
    broken = deepcopy(data)
    broken["rigs"][-1][field]["value"] = bad
    with pytest.raises((ValueError, TypeError)):
        validate_data(broken)


# S7 printed page 3, floater contract rows in print order:
# (rig, location, start, end, day rate or not_disclosed); customer names are not transcribed.
S7_CONTRACT_ROWS = [
    ("VALARIS DS-18", "Undisclosed", "Nov 26", "May 27", "not_disclosed"),
    ("VALARIS DS-18", "Gulf of America", "Jun 27", "Dec 29", "not_disclosed"),
    ("VALARIS DS-17", "Brazil", "Mar 26", "Jan 28", "not_disclosed"),
    ("VALARIS DS-16", "Gulf of America", "Jun 24", "Jun 26", "not_disclosed"),
    ("VALARIS DS-16", "Gulf of America", "Jun 26", "Dec 28", "not_disclosed"),
    ("VALARIS DS-15", "Cote d'Ivoire", "Sep 26", "May 27", "not_disclosed"),
    ("VALARIS DS-12", "Egypt", "Apr 26", "Apr 27", "not_disclosed"),
    ("VALARIS DS-10", "Nigeria", "Jun 26", "Jul 28", "not_disclosed"),
    ("VALARIS DS-9", "Angola", "Jul 22", "Jul 26", "not_disclosed"),
    ("VALARIS DS-9", "Angola", "Jul 26", "Jul 28", "not_disclosed"),
    ("VALARIS DS-8", "Brazil", "Dec 23", "Dec 26", 428000),
    ("VALARIS DS-8", "Brazil", "Mar 27", "May 29", "not_disclosed"),
    ("VALARIS DS-7", "Angola", "Jun 24", "Oct 26", "not_disclosed"),
    ("VALARIS DS-7", "Angola", "Oct 26", "Sep 27", "not_disclosed"),
    ("VALARIS DS-4", "Brazil", "Dec 24", "Nov 27", "not_disclosed"),
    ("VALARIS DS-4", "Brazil", "Nov 27", "Oct 30", "not_disclosed"),
]


def test_other_contractor_contract_values(data):
    block = data["other_contractor_contracts"]
    assert block["source_key"] == "S7" and block["page"] == 3
    assert [
        (r["rig"], r["location"], r["start"], r["end"], r["dayrate_usd"])
        for r in block["rows"]
    ] == S7_CONTRACT_ROWS
    assert [r for r in block["rows"] if r.get("letter_of_award")] == [block["rows"][0]]
    stacked = {r["rig"] for r in data["other_contractor_floaters"]["rows"]
               if r["section"] != "Drillships"}
    assert not stacked & {r["rig"] for r in block["rows"]}


@pytest.mark.parametrize("field, bad", [
    ("dayrate_usd", float("nan")), ("dayrate_usd", float("inf")),
    ("dayrate_usd", 0), ("dayrate_usd", -428000), ("dayrate_usd", None),
    ("dayrate_usd", True), ("dayrate_usd", np.bool_(True)),
    ("dayrate_usd", 428000.0), ("dayrate_usd", "428,000"),
    ("dayrate_usd", complex(428000, 0)), ("dayrate_usd", np.timedelta64(1, "D")),
    ("dayrate_usd", np.datetime64("2026-01-01")), ("dayrate_usd", "Not Disclosed"),
    ("start", "Dec-23"), ("start", "Dec 2023"), ("start", None), ("start", float("nan")),
    ("end", "Dec 22"), ("end", "Dex 26"), ("end", ""),
    ("rig", "VALARIS DS-99"), ("rig", "VALARIS DS-14"), ("rig", None),
    ("location", ""), ("location", None), ("location", np.nan), ("location", 0),
    ("location", " "), ("location", True), ("customer", "Shell"),
    ("letter_of_award", False), ("letter_of_award", "yes"),
])
def test_invalid_other_contractor_contract_rejected(data, field, bad):
    broken = deepcopy(data)
    broken["other_contractor_contracts"]["rows"][10][field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("defect", [
    "missing_block", "missing_column", "transocean_source", "page", "market_scope",
    "row_count", "unknown_key", "report_month",
])
def test_other_contractor_contract_layout_rejected(data, defect):
    broken = deepcopy(data)
    block = broken["other_contractor_contracts"]
    if defect == "missing_block":
        broken.pop("other_contractor_contracts")
    elif defect == "missing_column":
        for row in block["rows"]:
            row.pop("location")
    elif defect == "transocean_source":
        block["source_key"] = "S1"
    elif defect == "page":
        block["page"] = np.int32(3)
    elif defect == "market_scope":
        block["scope"] = "Market-wide dayrates."
    elif defect == "row_count":
        block["rows"].pop()
    elif defect == "unknown_key":
        block["rows"][0]["bop_rating_psi"] = 15000
    else:
        block["as_published_on"] = "2026-13-05"
    with pytest.raises((AssertionError, ValueError, TypeError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("start, end, dayrate", [
    ("Dec 26", "Dec 26", 428000),          # one-month term: start equals end
    ("Jan 00", "Dec 99", 1),               # first and last two-digit years
    ("Dec 23", "Dec 26", np.int32(428000)),
    ("Dec 23", "Dec 26", np.int64(428000)),
])
def test_other_contractor_contract_edges_accepted(data, start, end, dayrate):
    block = deepcopy(data["other_contractor_contracts"])
    row = block["rows"][10]
    row.update(start=start, end=end, dayrate_usd=dayrate)
    sources = {source["key"]: source for source in data["sources"]}
    floaters = {r["rig"] for r in data["other_contractor_floaters"]["rows"]
                if r["section"] == "Drillships"}
    validate_other_contractor_contracts(block, sources, floaters)


# S9 Operational Information, Floaters rows as printed:
# quarter ended -> (average rig utilization %, operating days, average dayrate USD).
S9_FLOATER_ROWS = {
    "2026-09-30": (63, 1398, 403113),
    "2025-09-30": (65, 1488, 423489),
    "2026-06-30": (59, 1335, 412650),
}


def test_noble_floater_statistics_values(data):
    block = data["other_contractor_operating_statistics"]
    printed = {row["quarter_ended"]: (
        row["average_rig_utilization_pct"], row["operating_days"],
        row["average_dayrate_usd"]) for row in block["rows"]}
    assert printed == S9_FLOATER_ROWS
    source = next(s for s in data["sources"] if s["key"] == "S9")
    assert source["published"] == "2026-10-26"
    assert source["url"].endswith(
        "/1895262/000189526226000147/exhibit991-q32026pressrele.htm")


@pytest.mark.parametrize("field, bad", [
    ("average_rig_utilization_pct", float("nan")),
    ("average_rig_utilization_pct", None),
    ("average_rig_utilization_pct", True),
    ("average_rig_utilization_pct", np.bool_(True)),
    ("average_rig_utilization_pct", "63 %"),
    ("average_rig_utilization_pct", 163),
    ("average_rig_utilization_pct", -1),
    ("average_rig_utilization_pct", complex(63, 0)),
    ("operating_days", 0),
    ("operating_days", 1398.5),
    ("operating_days", "1,398"),
    ("operating_days", np.bool_(True)),
    ("operating_days", np.int32(-1398)),
    ("average_dayrate_usd", float("inf")),
    ("average_dayrate_usd", None),
    ("average_dayrate_usd", True),
    ("quarter_ended", "2026-09-31"),
    ("segment", "Jackups"),
])
def test_invalid_noble_statistic_rejected(data, field, bad):
    broken = deepcopy(data)
    broken["other_contractor_operating_statistics"]["rows"][0][field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError)):
        validate_data(broken)


@pytest.mark.parametrize("defect", [
    "missing_column", "missing_block", "market_scope", "wrong_source",
    "checked_mismatch", "quarter_order",
])
def test_noble_statistics_layout_rejected(data, defect):
    broken = deepcopy(data)
    block = broken["other_contractor_operating_statistics"]
    if defect == "missing_column":
        for row in block["rows"]:
            row.pop("operating_days")
    elif defect == "missing_block":
        broken.pop("other_contractor_operating_statistics")
    elif defect == "market_scope":
        block["scope"] = "Market-wide floater utilization."
    elif defect == "wrong_source":
        block["source_key"] = "S8"
    elif defect == "checked_mismatch":
        block["checked"] = "2026-12-27"
    else:
        block["rows"].reverse()
    with pytest.raises((AssertionError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("utilization, days, dayrate", [
    (0, 1, 1), (100, 1, 1), (0.0, np.int32(1398), np.int64(403113)),
    (np.float64(100.0), 1398, 403113), (100.0 * (1 - 1e-12), 1, 1),
])
def test_noble_statistic_edges_accepted(data, utilization, days, dayrate):
    block = deepcopy(data["other_contractor_operating_statistics"])
    block["rows"][0].update(average_rig_utilization_pct=utilization,
                            operating_days=days, average_dayrate_usd=dayrate)
    sources = {source["key"]: source for source in data["sources"]}
    validate_noble_statistics(block, sources)


# S10 Appendix II as printed: quarter ended -> (average number of rigs on
# contract, average contractual dayrate in $ thousands, economic utilization %).
S10_ROWS = {
    "2026-09-30": (9, 376, 94.5),
    "2026-06-30": (10, 360, 95.5),
}
SEADRILL = "other_contractor_contract_revenue_statistics"


def test_seadrill_contract_revenue_values(data):
    block = data[SEADRILL]
    printed = {row["quarter_ended"]: (
        row["average_rigs_on_contract"],
        row["average_contractual_dayrate_usd_thousands"],
        row["economic_utilization_pct"]) for row in block["rows"]}
    assert printed == S10_ROWS
    source = next(s for s in data["sources"] if s["key"] == "S10")
    assert source["published"] == "2026-11-03"
    assert source["url"].endswith(
        "/1737706/000173770626000029/seadrillpressreleaseq32026.htm")


@pytest.mark.parametrize("field, bad", [
    ("economic_utilization_pct", float("nan")),
    ("economic_utilization_pct", None),
    ("economic_utilization_pct", True),
    ("economic_utilization_pct", np.bool_(True)),
    ("economic_utilization_pct", "94.5 %"),
    ("economic_utilization_pct", 100.5),
    ("economic_utilization_pct", -0.5),
    ("economic_utilization_pct", complex(94.5, 0)),
    ("economic_utilization_pct", float("inf")),
    ("average_rigs_on_contract", 0),
    ("average_rigs_on_contract", 9.5),
    ("average_rigs_on_contract", "9"),
    ("average_rigs_on_contract", np.int32(-9)),
    ("average_rigs_on_contract", np.bool_(True)),
    ("average_contractual_dayrate_usd_thousands", None),
    ("average_contractual_dayrate_usd_thousands", True),
    ("average_contractual_dayrate_usd_thousands", float("nan")),
    ("average_contractual_dayrate_usd_thousands", "376"),
    ("quarter_ended", "2026-09-31"),
    ("quarter_ended", None),
])
def test_invalid_seadrill_statistic_rejected(data, field, bad):
    validate_data(deepcopy(data))  # the unbroken file passes first
    broken = deepcopy(data)
    broken[SEADRILL]["rows"][0][field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError)):
        validate_data(broken)


@pytest.mark.parametrize("defect", [
    "missing_column", "missing_block", "market_scope", "wrong_source",
    "checked_mismatch", "quarter_order", "extra_field", "missing_source",
])
def test_seadrill_statistics_layout_rejected(data, defect):
    validate_data(deepcopy(data))  # the unbroken file passes first
    broken = deepcopy(data)
    block = broken[SEADRILL]
    if defect == "missing_column":
        for row in block["rows"]:
            row.pop("economic_utilization_pct")
    elif defect == "missing_block":
        broken.pop(SEADRILL)
    elif defect == "market_scope":
        block["scope"] = "Market-wide floater utilization."
    elif defect == "wrong_source":
        block["source_key"] = "S9"
    elif defect == "checked_mismatch":
        block["checked"] = "2026-12-27"
    elif defect == "quarter_order":
        block["rows"].reverse()
    elif defect == "extra_field":
        block["rows"][0]["average_dayrate_usd"] = 376000
    else:
        broken["sources"] = [s for s in broken["sources"] if s["key"] != "S10"]
    with pytest.raises((AssertionError, KeyError)):
        validate_data(broken)


@pytest.mark.parametrize("utilization, rigs, dayrate", [
    (0, 1, 1), (100, 1, 1), (0.0, np.int32(9), np.int64(376)),
    (np.float64(100.0), 10, 360), (100.0 * (1 - 1e-12), 1, 1),
    (sum([100 / 11] * 11), 9, 376), (sum([-1e-14] * 1), 9, 376),
])
def test_seadrill_statistic_edges_accepted(data, utilization, rigs, dayrate):
    block = deepcopy(data[SEADRILL])
    block["rows"][-1].update(economic_utilization_pct=utilization,
                             average_rigs_on_contract=rigs,
                             average_contractual_dayrate_usd_thousands=dayrate)
    sources = {source["key"]: source for source in data["sources"]}
    validate_seadrill_statistics(block, sources)


# S11 Noble 10-K 2025, Item 1 fleet table (printed page 9), floater rows as
# printed: rig -> (make, year built, water depth rating ft, drilling depth ft,
# location, status).
S11_DRILLSHIPS = {
    "Noble Bob Douglas": ("GustoMSC P10000", "2013", 12000, 40000, "Guyana", "Active"),
    "Noble Don Taylor": ("GustoMSC P10000", "2013", 12000, 40000, "Guyana", "Active"),
    "Noble Faye Kozack": ("Samsung 96000", "2013", 12000, 40000, "Brazil", "Active"),
    "Noble Gerry de Souza": ("Samsung 120000 Double Hull", "2011", 12000, 40000, "Nigeria", "Active"),
    "Noble Globetrotter I": ("Globetrotter Class", "2011", 10000, 30000, "Bulgaria", "Active"),
    "Noble Globetrotter II": ("Globetrotter Class", "2013", 10000, 30000, "US Gulf", "Held for sale"),
    "Noble Sam Croft": ("GustoMSC P10000", "2014", 12000, 40000, "Guyana", "Active"),
    "Noble Stanley Lafosse": ("Samsung 96000", "2014", 12000, 40000, "US Gulf", "Active"),
    "Noble Tom Madden": ("GustoMSC P10000", "2014", 12000, 40000, "Guyana", "Active"),
    "Noble Valiant": ("Samsung 96000", "2014", 12000, 40000, "Suriname", "Active"),
    "Noble Venturer": ("Samsung 96000", "2014", 12000, 40000, "Ghana", "Active"),
    "Noble Viking": ("Samsung 96000", "2014", 12000, 40000, "Philippines", "Active"),
    "Noble Voyager": ("Samsung 96000", "2015", 12000, 40000, "US Gulf", "Active"),
    "Noble BlackRhino": ("Gusto P10000", "2014", 12000, 40000, "US Gulf", "Active"),
    "Noble BlackHawk": ("Gusto P10000", "2014", 12000, 40000, "US Gulf", "Active"),
    "Noble BlackHornet": ("Gusto P10000", "2014", 12000, 40000, "US Gulf", "Active"),
    "Noble BlackLion": ("Gusto P10000", "2015", 12000, 40000, "US Gulf", "Active"),
}
S11_SEMISUBMERSIBLES = {
    "Noble Deliverer": ("DSS21-DPS2", "2010", 10000, 40000, "Malaysia", "Available"),
    "Noble Developer": ("DSS21-DPS2", "2009", 10000, 40000, "Suriname", "Active"),
    "Noble Discoverer": ("DSS21-DPS2", "2009", 10000, 40000, "Colombia", "Active"),
    "Noble Patriot": ("Bingo 3000", "1983", 1500, 20000, "UK", "Active"),
    "Ocean Apex": ("Enhanced Victory", "1976/2014", 6000, 30000, "Australia", "Available"),
    "Noble Courage": ("F&G ExD Millennium", "2009", 10000, 40000, "Brazil", "Active"),
    "Noble Endeavor": ("Enhanced Victory", "1975/2006", 10000, 35000, "South America", "Active"),
    "Ocean GreatWhite": ("Moss CS-60E", "2016", 10000, 35000, "Norway", "Active"),
}
NOBLE_FLOATERS = "noble_floaters"


def test_noble_floater_rows_as_printed(data):
    block = data[NOBLE_FLOATERS]
    printed = {
        section: {row["rig"]: (
            row["make"], row["year_built"], row["water_depth_rating_ft"],
            row["drilling_depth_capacity_ft"], row["location"], row["status"])
            for row in block["rows"] if row["section"] == section}
        for section in ("Drillships", "Semisubmersibles")}
    assert printed == {"Drillships": S11_DRILLSHIPS,
                       "Semisubmersibles": S11_SEMISUBMERSIBLES}
    assert [row["rig"] for row in block["rows"]] == [
        *S11_DRILLSHIPS, *S11_SEMISUBMERSIBLES]
    source = next(s for s in data["sources"] if s["key"] == "S11")
    assert source["published"] == "2026-02-12"
    assert source["url"].endswith("/1895262/000189526226000076/ne-20251231.htm")


@pytest.mark.parametrize("field, bad", [
    ("water_depth_rating_ft", float("nan")),
    ("water_depth_rating_ft", float("inf")),
    ("water_depth_rating_ft", None),
    ("water_depth_rating_ft", True),
    ("water_depth_rating_ft", np.bool_(True)),
    ("water_depth_rating_ft", "12,000"),
    ("water_depth_rating_ft", 12000.5),
    ("water_depth_rating_ft", 0),
    ("water_depth_rating_ft", np.int32(-12000)),
    ("water_depth_rating_ft", complex(12000, 0)),
    ("drilling_depth_capacity_ft", None),
    ("drilling_depth_capacity_ft", float("nan")),
    ("drilling_depth_capacity_ft", True),
    ("year_built", 2013),
    ("year_built", np.int32(2013)),
    ("year_built", None),
    ("year_built", "2013 "),
    ("year_built", "2027"),
    ("year_built", "1949"),
    ("year_built", "2014/1976"),
    ("year_built", "2013/2013"),
    ("year_built", "13"),
    ("status", "Idle"),
    ("status", None),
    ("location", ""),
    ("location", " "),
    ("location", float("nan")),
    ("make", None),
    ("make", 96000),
    ("rig", "VALARIS DS-8"),
    ("rig_type", "jackup"),
    ("section", "Jackups"),
])
def test_invalid_noble_floater_rejected(data, field, bad):
    validate_data(deepcopy(data))  # the unbroken file passes first
    broken = deepcopy(data)
    broken[NOBLE_FLOATERS]["rows"][0][field] = bad
    with pytest.raises((AssertionError, ValueError, TypeError)):
        validate_data(broken)


@pytest.mark.parametrize("defect", [
    "missing_column", "missing_block", "census_scope", "wrong_source",
    "checked_mismatch", "duplicate_rig", "extra_field", "missing_source",
    "page", "bop_rating_added", "last_row_dropped",
])
def test_noble_floater_layout_rejected(data, defect):
    validate_data(deepcopy(data))  # the unbroken file passes first
    broken = deepcopy(data)
    block = broken[NOBLE_FLOATERS]
    if defect == "missing_column":
        for row in block["rows"]:
            row.pop("water_depth_rating_ft")
    elif defect == "missing_block":
        broken.pop(NOBLE_FLOATERS)
    elif defect == "census_scope":
        block["scope"] = "Census of the floater market."
    elif defect == "wrong_source":
        block["source_key"] = "S9"
    elif defect == "checked_mismatch":
        block["checked"] = "2026-12-27"
    elif defect == "duplicate_rig":
        block["rows"][-1]["rig"] = block["rows"][0]["rig"]
    elif defect == "extra_field":
        block["rows"][0]["bop_rating_psi"] = 15000
    elif defect == "missing_source":
        broken["sources"] = [s for s in broken["sources"] if s["key"] != "S11"]
    elif defect == "page":
        block["page"] = True
    elif defect == "bop_rating_added":
        block["bop_rating_psi"] = 15000
    else:
        block["rows"].pop()
    with pytest.raises((AssertionError, KeyError, ValueError, TypeError)):
        validate_data(broken)


@pytest.mark.parametrize("index, depth, drilling, year", [
    (0, 1, 1, "1950"),
    (0, np.int32(12000), np.int64(40000), "2026"),
    (-1, 1500, 20000, "1950/2026"),
    (20, int(15 * 100.0), 20000, "1983"),
])
def test_noble_floater_edges_accepted(data, index, depth, drilling, year):
    block = deepcopy(data[NOBLE_FLOATERS])
    block["rows"][index].update(water_depth_rating_ft=depth,
                                drilling_depth_capacity_ft=drilling,
                                year_built=year)
    sources = {source["key"]: source for source in data["sources"]}
    validate_noble_floaters(block, sources)
