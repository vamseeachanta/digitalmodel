"""Open-dataset metadata records in the geotechnical database (#1205).

The records are discovery metadata only (readiness ``metadata_only``). They are
taken from the October research note, link to an existing source by ID and
never become soil-design inputs. All tests run offline.
"""

import copy
import dataclasses
import socket
from types import MappingProxyType

import pytest

from digitalmodel.geotechnical.database import _read_yaml, DEFAULT_PATH, load_database
from digitalmodel.geotechnical.database_schema import Dataset

DATASET_ID = "usgs-open-cpt"


@pytest.fixture(autouse=True)
def forbid_network(monkeypatch):
    def blocked(*args, **kwargs):
        raise AssertionError("network access attempted")

    monkeypatch.setattr(socket, "create_connection", blocked)


@pytest.fixture
def raw():
    return _read_yaml(DEFAULT_PATH)


def entry(**changes):
    base = {"dataset_id": "d1", "source_id": "S11", "content": "CPT soundings",
            "format": "CSV", "access_route": "doi 10.5066/P13M3WVY",
            "size_description": "not stated", "readiness": "metadata_only"}
    base.update(changes)
    return {key: value for key, value in base.items() if value is not ...}


def with_datasets(raw, datasets):
    data = copy.deepcopy(raw)
    data["datasets"] = datasets
    return data


def test_seeded_s11_record_is_linked_metadata_only():
    db = load_database()
    record = db.datasets[DATASET_ID]
    assert isinstance(record, Dataset)
    assert record.source_id == "S11"
    assert record.source is db.sources["S11"]
    assert record.readiness == "metadata_only"
    assert record.size_description == "not stated"
    assert "10.5066/P13M3WVY" in record.access_route
    assert record.citation == db.sources["S11"].citation
    assert record.reuse_terms == db.sources["S11"].reuse_terms


def test_unknown_dataset_id_raises_key_error():
    with pytest.raises(KeyError):
        load_database().datasets["no-such-dataset"]


def test_legacy_file_without_section_gives_empty_immutable_mapping(raw):
    data = copy.deepcopy(raw)
    data.pop("datasets", None)
    datasets = load_database(data).datasets
    assert isinstance(datasets, MappingProxyType) and len(datasets) == 0


def test_existing_sections_are_unchanged_by_the_new_section(raw):
    data = copy.deepcopy(raw)
    data.pop("datasets", None)
    before, after = load_database(data), load_database(raw)
    for name in ("sources", "rows", "quantities", "meta", "gaps", "excluded", "indexes"):
        assert getattr(before, name) == getattr(after, name)


@pytest.mark.parametrize("value", [None, {}, "datasets", 3])
def test_present_section_must_be_a_list(raw, value):
    with pytest.raises(ValueError):
        load_database(with_datasets(raw, value))


def test_duplicate_dataset_ids_rejected(raw):
    with pytest.raises(ValueError, match="duplicate id"):
        load_database(with_datasets(raw, [entry(), entry()]))


@pytest.mark.parametrize("field", ["dataset_id", "source_id", "content", "format",
                                   "access_route", "readiness"])
@pytest.mark.parametrize("value", [..., "", "   ", 7])
def test_missing_or_blank_required_field_rejected(raw, field, value):
    with pytest.raises(ValueError):
        load_database(with_datasets(raw, [entry(**{field: value})]))


@pytest.mark.parametrize("value", ["", "  ", 12])
def test_present_size_must_be_text(raw, value):
    with pytest.raises(ValueError):
        load_database(with_datasets(raw, [entry(size_description=value)]))


def test_absent_size_stays_none(raw):
    record = load_database(with_datasets(raw, [entry(size_description=...)])).datasets["d1"]
    assert record.size_description is None


@pytest.mark.parametrize("item", [None, "d1", ["d1"]])
def test_non_mapping_entry_rejected(raw, item):
    with pytest.raises(ValueError):
        load_database(with_datasets(raw, [item]))


def test_unknown_field_rejected(raw):
    with pytest.raises(ValueError, match="unknown"):
        load_database(with_datasets(raw, [entry(licence="CC0")]))


def test_unknown_source_rejected(raw):
    with pytest.raises(ValueError, match="unknown source"):
        load_database(with_datasets(raw, [entry(source_id="S99")]))


@pytest.mark.parametrize("readiness", ["verified", "design_input", "METADATA_ONLY"])
def test_unsupported_readiness_rejected(raw, readiness):
    with pytest.raises(ValueError, match="readiness"):
        load_database(with_datasets(raw, [entry(readiness=readiness)]))


def test_records_and_mapping_are_immutable():
    db = load_database()
    with pytest.raises(dataclasses.FrozenInstanceError):
        db.datasets[DATASET_ID].readiness = "verified"
    with pytest.raises(TypeError):
        db.datasets["new"] = db.datasets[DATASET_ID]


@pytest.mark.parametrize("source_id", ["S15", "S03"])  # redistribution "no", "not-stated"
def test_linking_does_not_change_source_standing(raw, source_id):
    unlinked = load_database(with_datasets(raw, [])).sources[source_id]
    db = load_database(with_datasets(raw, [entry(dataset_id="d1", source_id=source_id)]))
    linked = db.sources[source_id]
    assert linked is not unlinked
    assert dataclasses.asdict(linked) == dataclasses.asdict(unlinked)
    assert db.datasets["d1"].source is linked
    assert db.datasets["d1"].reuse_terms == unlinked.reuse_terms
    assert linked.redistribution == unlinked.redistribution != "yes"


def test_database_default_datasets_is_an_empty_read_only_mapping():
    db = load_database()
    names = [f.name for f in dataclasses.fields(db) if f.name != "datasets"]
    bare = type(db)(*(getattr(db, name) for name in names))
    assert isinstance(bare.datasets, MappingProxyType) and len(bare.datasets) == 0
    with pytest.raises(TypeError):
        bare.datasets["x"] = None
