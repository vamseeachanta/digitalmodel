# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""Offline contracts for the public vessel datasets and synthetic records."""

import json
import re
from copy import deepcopy
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "assets" / "data"
URL = "https://example.org/vessel"
DATE = "2026-10-11T12:00:00Z"
PIPELAY_QUEUE = (
    ("DB50", "McDermott", ("db50", "derrickbarge50")),
    ("DB30", "McDermott", ("db30", "derrickbarge30")),
    ("Seven Borealis", "Subsea7", ("sevenborealis",)),
    ("Castorone", "Saipem", ("castorone",)),
)
HLV_QUEUE = (
    ("Bokalift 2", "Boskalis", ("bokalift2",)),
    ("Bokalift 1", "Boskalis", ("bokalift1",)),
    ("Les Alizés", "Jan De Nul", ("lesalizés", "lesalizes")),
    ("Orion", "DEME", ("orion",)),
    ("Gulliver", "DEME", ("gulliver",)),
    ("Svanen", "Van Oord", ("svanen",)),
    ("DB50", "McDermott", ("db50", "derrickbarge50")),
)


def batch_row_match(name, keys, rows, kind, readme):
    found = [
        row
        for row in rows
        if "".join(c for c in row["vessel_name"].casefold() if c.isalnum()) in keys
    ]
    assert len(found) <= 1, f"Duplicate batch row: {name} ({kind})"
    gap = re.findall(rf"^- {re.escape(name)} \({kind}\): (.+)$", readme, re.MULTILINE)
    assert len(gap) <= 1
    reason = gap[0].split(";", 1)[0] if gap else None
    assert not (found and gap), f"Row also listed as gap: {name} ({kind})"
    reasons = {
        "refused",
        "not published",
        "conflicting values",
        "name differs",
        "no headline value",
        "batch cap",
    }
    if not found:
        assert reason in reasons, f"Missing batch gap: {name} ({kind})"
    else:
        assert name.casefold() in readme.casefold(), f"Missing locator: {name}"
    return found[0] if found else None, reason


def assert_batch_row(row, kind, owner, retrieved):
    assert row["owner"] == owner
    assert row["source_url"] in retrieved
    if kind == "hlv":
        assert row["crane_capacity_tonnes"] is not None
        assert row["crane_capacity_basis"] in ("individual", "combined")
    else:
        assert any(
            row[field]
            for field in (
                "tensioner_capacity_tonnes",
                "max_pipe_diameter_inches",
                "lay_methods",
            )
        )


def assert_queue_rows(kind, queue, rows, readme, retrieved):
    matches, gaps, owners, picked = [], [], set(), set()
    for name, owner, keys in queue:
        row, reason = batch_row_match(name, keys, rows, kind, readme)
        matches.append(row is not None)
        gaps.append(reason)
        if row is not None:
            assert_batch_row(row, kind, owner, retrieved)
            owners.add(owner)
            picked.add((kind, name))
    count = sum(matches)
    assert 1 <= count <= 4, f"New {kind} rows: {count}"
    last = max(i for i, matched in enumerate(matches) if matched)
    assert all(
        matched or (reason is not None and reason != "batch cap")
        for matched, reason in zip(matches[:last], gaps[:last], strict=True)
    ), f"Queue entry skipped for batch cap before last {kind} row"
    available = [
        entry[0]
        for entry, yes, reason in zip(queue, matches, gaps, strict=True)
        if yes or reason == "batch cap"
    ]
    return count, owners, picked, available


def assert_batch_two(data_dir, *, retrieval_day=None):
    """Apply the same acceptance contract to committed and synthetic batches."""
    readme = (data_dir / "vessel_specs_README.md").read_text(encoding="utf-8")
    manifest = json.loads(
        (data_dir / "vessel_specs_provenance.json").read_text(encoding="utf-8")
    )
    retrieved = {
        s["source_url"] for s in manifest["sources"] if s["status"] == "retrieved"
    }
    counts, owners, picked, available = [], set(), set(), {}
    for kind, queue in (("pipelay", PIPELAY_QUEUE), ("hlv", HLV_QUEUE)):
        rows = json.loads(
            (data_dir / f"vessel_specs_{kind}.json").read_text(encoding="utf-8")
        )
        if retrieval_day:
            # The allocation cap applied only to the November collection.
            rows = [r for r in rows if r["retrieved_utc"][:10] == retrieval_day]
        count, queue_owners, queue_picked, available[kind] = assert_queue_rows(
            kind, queue, rows, readme, retrieved
        )
        counts.append(count)
        owners.update(queue_owners)
        picked.update(queue_picked)
    assert 4 <= sum(counts) <= 5
    assert len(owners) >= 2
    expected = []
    for preferred in ("pipelay", "hlv", "pipelay", "hlv", "hlv"):
        alternate = "hlv" if preferred == "pipelay" else "pipelay"
        for kind in (preferred, alternate):
            if available[kind] and sum(k == kind for k, _ in expected) < 4:
                expected.append((kind, available[kind].pop(0)))
                break
    assert picked == set(expected[: sum(counts)]), "Batch selection must alternate"


def test_committed_datasets_cover_batch_two():
    assert_batch_two(DATA, retrieval_day="2026-11-14")


def fleet(kind):
    rows = json.loads((DATA / f"vessel_specs_{kind}.json").read_text(encoding="utf-8"))
    return {row["vessel_name"]: row for row in rows}


def test_heavy_lift_fleet_coverage_and_crane_ratings():
    vessels = fleet("hlv")
    assert len(vessels) >= 30
    for name, owner in (
        ("Thialf", "Heerema"),
        ("Sleipnir", "Heerema"),
        ("Pioneering Spirit", "Allseas"),
        ("Bokalift 1", "Boskalis"),
        ("Bokalift 2", "Boskalis"),
        ("Svanen", "Van Oord"),
        ("Les Alizés", "Jan De Nul"),
        ("Orion", "DEME"),
        ("DB30", "McDermott"),
        ("DB50", "McDermott"),
        ("DB101", "McDermott"),
    ):
        assert vessels[name]["owner"] == owner
    assert all(row["crane_capacity_tonnes"] for row in vessels.values())
    assert vessels["Thialf"]["crane_capacity_tonnes"] == 14200
    assert vessels["Thialf"]["crane_capacity_basis"] == "combined"
    spirit = vessels["Pioneering Spirit"]
    assert spirit["crane_capacity_tonnes"] == 5000
    assert spirit["crane_capacity_basis"] == "individual"
    assert vessels["Bokalift 2"]["deck_area_m2"] == 7500
    assert vessels["Bokalift 2"]["dp_class"] == "DP-2"
    assert vessels["Saipem 3000"]["bollard_pull_tonnes"] == 288


def test_wind_orca_main_hook_rating():
    """Cadeler, Wind Orca, June 2026, PDF page 2, main hook at 40 m radius."""
    sheet = (
        "https://www.cadeler.com/assets/uploads/PDFs/Vessels-Specifications/"
        "ORCA_Tech_specs.pdf"
    )
    vessel = fleet("hlv")["Wind Orca"]
    assert vessel["source_url"] == sheet
    for field, expected in {
        "owner": "Cadeler",
        "crane_capacity_tonnes": 1600,
        "crane_capacity_basis": "individual",
        "deck_area_m2": 4300,
        "dp_class": "DP-2",
    }.items():
        assert vessel[field] == expected
        assert vessel["field_sources"][field] == sheet


@pytest.mark.parametrize(
    "name, owner, tonnes, basis, deck_m2, dp_class, edition, sheet",
    [
        # Heerema, Balder, PDF page 2, tandem lift.
        (
            "Balder",
            "Heerema",
            6300,
            "combined",
            None,
            "DP-3",
            "June 2020",
            "https://www.heerema.com/hubfs/HMC%20Equipment%20Folder%20-%20Balder.pdf",
        ),
        # Offshore, row 19, dual lift at 100 ft. 8,000 st = 7,257.47792 t.
        (
            "Hermod",
            "Heerema",
            7257,
            "combined",
            None,
            None,
            "2008",
            "https://img.offshore-mag.com/files/base/ebm/os/document/2019/06/"
            "0108_heavy_lift_poster.5cf5785d0e47b.pdf?"
            "dl=0108_heavy_lift_poster.5cf5785d0e47b.pdf",
        ),
        # Jan De Nul, Voltaire, PDF page 2, main crane and cargo deck.
        (
            "Voltaire",
            "Jan De Nul",
            3200,
            "individual",
            7000,
            "DP-2",
            "2026",
            "https://www.jandenul.com/sites/default/files/public/Voltaire_2026.pdf",
        ),
    ],
    ids=["balder", "hermod", "voltaire"],
)
def test_dated_heavy_lift_sheets(
    name, owner, tonnes, basis, deck_m2, dp_class, edition, sheet
):
    vessel = fleet("hlv")[name]
    assert vessel["source_url"] == sheet
    manifest = json.loads((DATA / "vessel_specs_provenance.json").read_text("utf-8"))
    sources = {s["source_url"]: s for s in manifest["sources"]}
    assert edition in sources[sheet]["source_vintage"]
    facts = {
        "vessel_name": name,
        "owner": owner,
        "crane_capacity_tonnes": tonnes,
        "crane_capacity_basis": basis,
        "deck_area_m2": deck_m2,
        "dp_class": dp_class,
        "dp_notation_source": None,
        "bollard_pull_tonnes": None,
    }
    assert {key: vessel[key] for key in facts} == facts
    assert vessel["field_sources"] == {
        key: sheet for key, value in facts.items() if value is not None
    }


def test_survey_units_are_converted_to_metric():
    hlv = fleet("hlv")
    for name, short_tons in (("DB30", 3080), ("DB50", 4400), ("DB101", 3500)):
        assert hlv[name]["crane_capacity_tonnes"] == round(short_tons * 0.90718474)
    pipe = fleet("pipelay")
    assert pipe["DB30"]["tensioner_capacity_tonnes"] == round(550 * 0.45359237, 1)
    assert pipe["DB30"]["water_depth_min_m"] == pytest.approx(20 * 0.3048)
    assert pipe["DB50"]["water_depth_min_m"] == pytest.approx(400 * 0.3048)
    assert pipe["DB50"]["water_depth_max_m"] is None


def test_pipelay_fleet_covers_methods_and_operating_depths():
    vessels = fleet("pipelay")
    for name in ("Solitaire", "Pioneering Spirit", "Lorelay"):
        assert vessels[name]["owner"] == "Allseas"
        assert vessels[name]["lay_methods"] == ["S-lay"]
    for name in ("DB30", "DB50", "DB101"):
        assert vessels[name]["owner"] == "McDermott"
    assert vessels["DB30"]["lay_methods"] == ["S-lay"]
    assert vessels["DB30"]["max_pipe_diameter_inches"] == 60
    assert set(vessels["DB50"]["lay_methods"]) == {"J-lay", "reel-lay"}
    assert vessels["DB50"]["max_pipe_diameter_inches"] == 20
    assert vessels["DB101"]["max_pipe_diameter_inches"] is None
    assert vessels["North Ocean 105"]["lay_methods"] == ["reel-lay"]
    assert vessels["Saipem 7000"]["lay_methods"] == ["J-lay"]
    assert vessels["Saipem 7000"]["water_depth_max_m"] == 3000
    shallow = vessels["Castoro 12"]
    assert shallow["tensioner_capacity_tonnes"] == 30
    assert (shallow["water_depth_min_m"], shallow["water_depth_max_m"]) == (1.4, 12)
    assert vessels["Solitaire"]["record_water_depth_m"] == 2775
    assert vessels["Solitaire"]["water_depth_max_m"] is None


@pytest.fixture
def validator():
    module = ROOT / "src/digitalmodel/data_systems/vessel_specs.py"
    assert module.exists(), "Vessel-spec validator is required"
    from digitalmodel.data_systems.vessel_specs import validate_rows

    return validate_rows


@pytest.fixture
def manifest():
    return {
        "sources": [
            {
                "source_url": URL,
                "retrieved_utc": DATE,
                "status": "retrieved",
                "sha256": "a" * 64,
                "size_bytes": 42,
                "licence_terms": "Synthetic test source; no real vessel.",
            }
        ]
    }


@pytest.fixture
def row():
    return {
        "vessel_name": "Example Lift",
        "owner": "Example Operator",
        "crane_capacity_tonnes": 100,
        "crane_capacity_basis": "combined",
        "deck_area_m2": None,
        "dp_class": None,
        "dp_notation_source": None,
        "bollard_pull_tonnes": None,
        "source_url": URL,
        "retrieved_utc": DATE,
        "field_sources": {
            "vessel_name": URL,
            "owner": URL,
            "crane_capacity_tonnes": URL,
            "crane_capacity_basis": URL,
        },
    }


@pytest.mark.parametrize("kind", ["hlv", "pipelay"])
def test_committed_datasets_validate(kind):
    from importlib import import_module

    path = DATA / f"vessel_specs_{kind}.json"
    assert path.exists(), "Sourced dataset is required"
    module = import_module("digitalmodel.data_systems.vessel_specs")
    rows = module.read_json(path)
    assert rows, "Dataset must include sourced vessels"
    module.validate_dataset(DATA, kind)
    for row in rows:
        assert row["source_url"].startswith("https://")
        assert row["retrieved_utc"].endswith(("Z", "+00:00"))


@pytest.mark.parametrize(
    "field,value",
    [
        ("source_url", None),
        ("source_url", "http://example.org/vessel"),
        ("source_url", "https://"),
        ("source_url", "https://bad host/vessel"),
        ("crane_capacity_tonnes", -1),
        ("crane_capacity_tonnes", 0),
        ("crane_capacity_tonnes", True),
        ("retrieved_utc", "2026-02-30T00:00:00Z"),
        ("retrieved_utc", "2026-10-11"),
        ("retrieved_utc", "2099-01-01T00:00:00Z"),
        ("deck_area_m2", float("nan")),
    ],
)
def test_rejects_invalid_fields(validator, manifest, row, field, value):
    row[field] = value
    with pytest.raises(ValueError):
        validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


def test_rejects_missing_source_url(validator, manifest, row):
    del row["source_url"]
    with pytest.raises(ValueError):
        validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


def test_rejects_duplicate_names(validator, manifest, row):
    duplicate = deepcopy(row)
    duplicate["vessel_name"] = " example lift "
    with pytest.raises(ValueError, match="Duplicate"):
        validator([row, duplicate], DATA / "vessel_specs_hlv.schema.json", manifest)


@pytest.mark.parametrize("mutation", ["missing", "unknown", "refused", "date"])
def test_rejects_untraceable_fields(validator, manifest, row, mutation):
    if mutation == "missing":
        del row["field_sources"]["crane_capacity_tonnes"]
    elif mutation == "unknown":
        row["field_sources"]["crane_capacity_tonnes"] = "https://example.org/other"
    elif mutation == "refused":
        manifest["sources"][0]["status"] = "refused"
    else:
        row["retrieved_utc"] = "2026-10-10T12:00:00Z"
    with pytest.raises(ValueError):
        validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


def test_accepts_known_values_and_null_gaps(validator, manifest, row):
    validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


@pytest.mark.parametrize("text", ['{"x":1,"x":2}', '{"x":NaN}'])
def test_rejects_ambiguous_json(text):
    assert (ROOT / "src/digitalmodel/data_systems/vessel_specs.py").exists()
    from digitalmodel.data_systems.vessel_specs import parse_json

    with pytest.raises(ValueError):
        parse_json(text)


@pytest.mark.parametrize(
    "field,value",
    [
        ("water_depth_min_m", 200),
        ("water_depth_max_m", 50),
    ],
)
def test_rejects_reversed_operating_depths(validator, manifest, field, value):
    row = {
        "vessel_name": "Example Lay",
        "owner": "Example Operator",
        "dp_class": None,
        "dp_notation_source": None,
        "source_url": URL,
        "retrieved_utc": DATE,
        "lay_methods": ["S-lay"],
        "tensioner_capacity_tonnes": 100,
        "max_pipe_diameter_inches": 10,
        "water_depth_min_m": 100,
        "water_depth_max_m": 150,
        "record_water_depth_m": None,
    }
    row[field] = value
    row["field_sources"] = {
        key: URL
        for key, value in row.items()
        if value is not None and key not in ("source_url", "retrieved_utc")
    }
    with pytest.raises(ValueError, match="reversed"):
        validator([row], DATA / "vessel_specs_pipelay.schema.json", manifest)


@pytest.mark.parametrize("omit_basis", [False, True], ids=["null", "omitted"])
def test_rejects_capacity_without_basis(validator, manifest, row, omit_basis):
    if omit_basis:
        del row["crane_capacity_basis"]
    else:
        row["crane_capacity_basis"] = None
    del row["field_sources"]["crane_capacity_basis"]
    with pytest.raises(ValueError, match="basis"):
        validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


@pytest.mark.parametrize(
    "field,value", [("sha256", "bad"), ("size_bytes", -1), ("licence_terms", "")]
)
def test_rejects_incomplete_manifest(validator, manifest, row, field, value):
    manifest["sources"][0][field] = value
    with pytest.raises(ValueError):
        validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


def test_rejects_mixed_positioning_vocabulary(validator, manifest, row):
    row["dp_class"] = "NMD Class III"
    row["field_sources"]["dp_class"] = URL
    with pytest.raises(ValueError, match="Schema"):
        validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)


def test_source_notation_retains_only_normalised_class_and_locator(
    validator, manifest, row
):
    row["dp_notation_source"] = "DP-3; printed page 3"
    row["field_sources"]["dp_notation_source"] = URL
    validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)
    for wording in ("DP3", "NMD Class III", "DP-3", "Unmapped notation"):
        row["dp_notation_source"] = wording
        with pytest.raises(ValueError, match="Schema"):
            validator([row], DATA / "vessel_specs_hlv.schema.json", manifest)
