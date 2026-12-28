"""Tests for the starter cited foam criteria library (#1586).

Contract under test:

- every shipped entry loads into a validated ``FoamCriterion`` whose
  ``Citation`` carries standard, edition and clause (all non-empty);
- editions are explicit — no uncited defaults;
- selection by key works and a typo surfaces the known keys;
- ``verify_against_source`` is an explicit boolean per entry, and flagged
  entries carry the VERIFY marker in the citation note so the flag follows
  the value into output CSVs;
- the routed workflow accepts ``criteria_library`` keys and refuses a
  silent collision with an inline criterion.
"""

import csv
from pathlib import Path

import pytest
import yaml

from digitalmodel.foam_system.criteria_library import (
    LIBRARY_PATH,
    VERIFY_MARKER,
    LibraryEntry,
    get_criterion,
    list_criteria,
    load_criteria_library,
)
from digitalmodel.foam_system.sizing import FoamCriterion
from digitalmodel.foam_system.workflow import router

EXPECTED_STARTER_KEYS = {
    # NFPA 11 (2021) fixed-roof surface / floating-roof seal / spill rates
    "nfpa11_fixed_roof_surface_flash_37_8_to_60c",
    "nfpa11_fixed_roof_surface_flash_below_37_8c",
    "nfpa11_floating_roof_seal_top_of_seal_foam_dam",
    "nfpa11_hydrocarbon_spill_portable",
    # SOLAS FSS Code fixed deck foam rate bases
    "fss_deck_foam_cargo_deck_area",
    "fss_deck_foam_largest_tank_section",
    "fss_deck_foam_largest_monitor_area",
    # IMO MODU Code helideck rate
    "imo_modu_helideck_foam",
}


# -- library contract ---------------------------------------------------------


def test_library_ships_with_module():
    assert LIBRARY_PATH.is_file()
    assert LIBRARY_PATH.parent.name == "data"
    assert LIBRARY_PATH.parent.parent.name == "foam_system"


def test_every_entry_validates_citation_contract():
    library = load_criteria_library()
    assert EXPECTED_STARTER_KEYS <= set(library)
    for key, entry in library.items():
        assert isinstance(entry, LibraryEntry)
        assert entry.key == key
        criterion = entry.criterion
        assert isinstance(criterion, FoamCriterion)
        assert criterion.key == key
        assert criterion.application_rate_lpm_per_m2 > 0.0
        assert criterion.discharge_time_min > 0.0
        # Citation contract: all three mandatory fields present and non-empty.
        citation = criterion.citation
        assert citation.standard.strip(), key
        assert citation.edition.strip(), key
        assert citation.clause.strip(), key
        assert citation.label().startswith(f"{citation.standard} ({citation.edition})")
        # Selection metadata.
        assert entry.application.strip(), key
        assert isinstance(entry.verify_against_source, bool)


def test_raw_yaml_has_no_uncited_defaults():
    payload = yaml.safe_load(LIBRARY_PATH.read_text(encoding="utf-8"))
    assert payload["schema_version"] == 1
    for key, item in payload["criteria"].items():
        citation = item.get("citation")
        assert isinstance(citation, dict), key
        for field in ("standard", "edition", "clause"):
            assert str(citation.get(field, "")).strip(), f"{key}.citation.{field}"
        assert isinstance(item.get("verify_against_source"), bool), key


def test_verify_flag_marks_citation_note():
    library = load_criteria_library()
    flagged = {k for k, e in library.items() if e.verify_against_source}
    confident = set(library) - flagged
    assert flagged, "expected at least one verify_against_source entry"
    assert confident, "expected at least one confident entry"
    for key in flagged:
        assert VERIFY_MARKER in library[key].criterion.citation.note, key
    for key in confident:
        assert VERIFY_MARKER not in library[key].criterion.citation.note, key
    # The FSS Code deck-foam rate bases are verbatim and stable; the NFPA
    # clause numbering and MODU helideck basis must be confirmed.
    assert "fss_deck_foam_largest_tank_section" in confident
    assert "imo_modu_helideck_foam" in flagged


def test_known_values_spot_check():
    library = load_criteria_library()
    deck = library["fss_deck_foam_cargo_deck_area"].criterion
    assert deck.application_rate_lpm_per_m2 == pytest.approx(0.6)
    assert deck.discharge_time_min == pytest.approx(20.0)
    assert deck.citation.standard == "SOLAS FSS Code"
    tank = library["fss_deck_foam_largest_tank_section"].criterion
    assert tank.application_rate_lpm_per_m2 == pytest.approx(6.0)
    fixed_roof = library["nfpa11_fixed_roof_surface_flash_below_37_8c"].criterion
    assert fixed_roof.application_rate_lpm_per_m2 == pytest.approx(4.1)
    assert fixed_roof.discharge_time_min == pytest.approx(55.0)
    assert fixed_roof.citation.standard == "NFPA 11"
    assert fixed_roof.citation.edition == "2021"


# -- selection API -------------------------------------------------------------


def test_get_criterion_by_key():
    criterion = get_criterion("fss_deck_foam_largest_monitor_area")
    assert criterion.application_rate_lpm_per_m2 == pytest.approx(3.0)
    assert "1250" in criterion.citation.note


def test_unknown_key_lists_known_keys():
    with pytest.raises(ValueError, match="known keys") as excinfo:
        get_criterion("nope_not_a_rate")
    assert "fss_deck_foam_cargo_deck_area" in str(excinfo.value)


def test_list_criteria_sorted():
    entries = list_criteria()
    keys = [entry.key for entry in entries]
    assert keys == sorted(keys)
    assert EXPECTED_STARTER_KEYS <= set(keys)


# -- loader validation ---------------------------------------------------------


def _write_library(tmp_path: Path, text: str) -> Path:
    path = tmp_path / "library.yml"
    path.write_text(text, encoding="utf-8")
    return path


def test_loader_rejects_missing_citation(tmp_path):
    path = _write_library(
        tmp_path,
        "schema_version: 1\n"
        "criteria:\n"
        "  bad_entry:\n"
        "    application: some rate\n"
        "    application_rate_lpm_per_m2: 4.1\n"
        "    discharge_time_min: 30.0\n"
        "    verify_against_source: false\n",
    )
    with pytest.raises(ValueError, match="citation is required"):
        load_criteria_library(path)


def test_loader_rejects_missing_edition(tmp_path):
    path = _write_library(
        tmp_path,
        "schema_version: 1\n"
        "criteria:\n"
        "  bad_entry:\n"
        "    application: some rate\n"
        "    application_rate_lpm_per_m2: 4.1\n"
        "    discharge_time_min: 30.0\n"
        "    verify_against_source: false\n"
        "    citation: {standard: NFPA 11, edition: '', clause: x}\n",
    )
    with pytest.raises(ValueError, match="citation.edition"):
        load_criteria_library(path)


def test_loader_rejects_implicit_verify_flag(tmp_path):
    path = _write_library(
        tmp_path,
        "schema_version: 1\n"
        "criteria:\n"
        "  bad_entry:\n"
        "    application: some rate\n"
        "    application_rate_lpm_per_m2: 4.1\n"
        "    discharge_time_min: 30.0\n"
        "    citation: {standard: NFPA 11, edition: '2021', clause: x}\n",
    )
    with pytest.raises(ValueError, match="verify_against_source"):
        load_criteria_library(path)


def test_loader_rejects_wrong_schema_version(tmp_path):
    path = _write_library(tmp_path, "schema_version: 2\ncriteria: {}\n")
    with pytest.raises(ValueError, match="schema_version"):
        load_criteria_library(path)


# -- workflow integration -------------------------------------------------------


def _library_config(tmp_path: Path) -> dict:
    return {
        "basename": "foam_system_sizing",
        "_config_dir_path": str(tmp_path),
        "foam_system_sizing": {
            "criteria_library": [
                "fss_deck_foam_cargo_deck_area",
                "fss_deck_foam_largest_tank_section",
            ],
            "protected_areas": [
                {"name": "cargo deck area basis", "area_m2": 3000.0,
                 "criterion": "fss_deck_foam_cargo_deck_area"},
                {"name": "largest tank sectional area basis", "area_m2": 500.0,
                 "criterion": "fss_deck_foam_largest_tank_section"},
            ],
            "demand_policy": "max",
            "concentrate": {"concentration_percent": 3.0, "reserve_percent": 0.0},
            "output_dir": "results",
        },
    }


def test_workflow_selects_library_entries_by_key(tmp_path):
    out = router(_library_config(tmp_path))["foam_system_sizing"]
    demand = out["demand"]
    # greatest of the FSS rate bases governs: 500 m2 x 6.0 = 3000 L/min
    assert demand["governing_area"] == "largest tank sectional area basis"
    assert demand["design_solution_flow_lpm"] == pytest.approx(3000.0)
    rows = list(csv.DictReader(
        (tmp_path / "results" / "foam_system_sizing_foam_demand.csv").open()
    ))
    assert rows[0]["criterion"] == "fss_deck_foam_cargo_deck_area"
    assert "SOLAS FSS Code (Res. MSC.98(73)" in rows[0]["citation"]
    assert "para. 2.2.1.1, item 1" in rows[0]["citation"]


def test_workflow_mixes_library_and_inline_criteria(tmp_path):
    cfg = _library_config(tmp_path)
    settings = cfg["foam_system_sizing"]
    settings["criteria"] = {
        "vendor_monitor": {
            "application_rate_lpm_per_m2": 10.0,
            "discharge_time_min": 30.0,
            "citation": {"standard": "Vendor datasheet", "edition": "Rev A",
                         "clause": "performance table"},
        }
    }
    settings["protected_areas"].append(
        {"name": "vendor area", "area_m2": 100.0, "criterion": "vendor_monitor"}
    )
    out = router(cfg)["foam_system_sizing"]
    names = {row["name"] for row in out["demand"]["per_area"]}
    assert "vendor area" in names


def test_workflow_rejects_library_inline_collision(tmp_path):
    cfg = _library_config(tmp_path)
    cfg["foam_system_sizing"]["criteria"] = {
        "fss_deck_foam_cargo_deck_area": {
            "application_rate_lpm_per_m2": 99.0,
            "discharge_time_min": 1.0,
            "citation": {"standard": "X", "edition": "Y", "clause": "Z"},
        }
    }
    with pytest.raises(ValueError, match="collides with the criteria_library"):
        router(cfg)


def test_workflow_rejects_unknown_library_key(tmp_path):
    cfg = _library_config(tmp_path)
    cfg["foam_system_sizing"]["criteria_library"].append("bogus_key")
    with pytest.raises(ValueError, match="bogus_key"):
        router(cfg)


def test_workflow_rejects_empty_library_list(tmp_path):
    cfg = _library_config(tmp_path)
    cfg["foam_system_sizing"]["criteria_library"] = []
    with pytest.raises(ValueError, match="criteria_library"):
        router(cfg)


def test_verify_marker_flows_into_demand_csv(tmp_path):
    cfg = _library_config(tmp_path)
    settings = cfg["foam_system_sizing"]
    settings["criteria_library"] = ["imo_modu_helideck_foam"]
    settings["protected_areas"] = [
        {"name": "helideck", "area_m2": 300.0, "criterion": "imo_modu_helideck_foam"}
    ]
    router(cfg)
    rows = list(csv.DictReader(
        (tmp_path / "results" / "foam_system_sizing_foam_demand.csv").open()
    ))
    assert VERIFY_MARKER in rows[0]["citation"]


def test_monitor_minimum_governs_flow_and_volume():
    from digitalmodel.foam_system.sizing import ProtectedArea, concentrate_quantity, foam_demand

    # IMO MSC.339(91), chapter 14, 2.2.1.1. Area products give 720, 900 and 900.
    sizes = {"cargo_deck_area": 1200, "largest_tank_section": 150, "largest_monitor_area": 300}
    demand = foam_demand([ProtectedArea(k, a, get_criterion("fss_deck_foam_" + k))
                          for k, a in sizes.items()])
    assert demand.design_solution_flow_lpm == 1250
    assert concentrate_quantity(demand, 3).total_concentrate_l == 750


def test_deck_rate_sources():
    for i, basis in enumerate(("cargo_deck_area", "largest_tank_section", "largest_monitor_area"), 1):
        source = get_criterion("fss_deck_foam_" + basis).citation
        assert f"para. 2.2.1.1, item {i}" in source.clause


# FIX 081 round 2, point 1: 300 m2 x 3 = 900 L/min < 1250 L/min monitor minimum.
# Library and inline selection must both give 1250 L/min and 1250 x 20 x 0.03 = 750 L.
def _monitor_config(tmp_path, criteria=None, library=None):
    settings = {
        "protected_areas": [{"name": "monitor", "area_m2": 300.0, "criterion": "mon"}],
        "demand_policy": "max",
        "concentrate": {"concentration_percent": 3.0, "reserve_percent": 0.0},
        "proportioner": {"min_solution_flow_lpm": 100.0, "max_solution_flow_lpm": 1000.0,
                         "max_concentrate_flow_lpm": 30.0, "rated_concentration_percent": 3.0},
        "output_dir": "results",
    }
    if criteria is not None:
        settings["criteria"] = criteria
    if library is not None:
        settings["criteria_library"] = library
        settings["protected_areas"][0]["criterion"] = library[0]
    return {"basename": "foam_system_sizing", "_config_dir_path": str(tmp_path),
            "foam_system_sizing": settings}


def test_inline_criterion_keeps_monitor_minimum(tmp_path):
    from dataclasses import asdict

    key = "fss_deck_foam_largest_monitor_area"
    library = router(_monitor_config(tmp_path / "a", library=[key]))["foam_system_sizing"]
    inline_item = asdict(get_criterion(key)) | {"key": "mon"}
    inline = router(_monitor_config(tmp_path / "b", criteria={"mon": inline_item}))[
        "foam_system_sizing"]
    for out in (library, inline):
        assert out["demand"]["design_solution_flow_lpm"] == 1250
        assert out["concentrate_result"]["total_concentrate_l"] == pytest.approx(750)
        # 1250 L/min > 1000 L/min rating; 1250 x 0.03 = 37.5 L/min > 30 L/min limit.
        # Without the minimum, 900 L/min and 27 L/min passed both.
        prop = out["proportioner_result"]
        assert prop["solution_flow_ok"] is False and prop["concentrate_flow_ok"] is False
        assert prop["ok"] is False


@pytest.mark.parametrize("minimum", [-1.0, float("nan"), float("inf"), True, None, "1250", 1j])
def test_inline_minimum_flow_is_validated(tmp_path, minimum):
    item = {"application_rate_lpm_per_m2": 3.0, "discharge_time_min": 20.0,
            "minimum_flow_lpm": minimum,
            "citation": {"standard": "X", "edition": "Y", "clause": "Z"}}
    with pytest.raises(ValueError, match="minimum_flow_lpm"):
        router(_monitor_config(tmp_path, criteria={"mon": item}))


def test_inline_minimum_accepts_numpy_integer(tmp_path):
    import numpy as np

    item = {"application_rate_lpm_per_m2": np.int32(3), "discharge_time_min": np.int32(20),
            "minimum_flow_lpm": np.int32(1250),
            "citation": {"standard": "X", "edition": "Y", "clause": "Z"}}
    out = router(_monitor_config(tmp_path, criteria={"mon": item}))["foam_system_sizing"]
    assert out["demand"]["design_solution_flow_lpm"] == 1250


@pytest.mark.parametrize("extra", [{"minimum_flow": 1250.0}, {"key": "other"}])
def test_inline_criterion_refuses_fields_it_would_drop(tmp_path, extra):
    item = {"application_rate_lpm_per_m2": 3.0, "discharge_time_min": 20.0,
            "citation": {"standard": "X", "edition": "Y", "clause": "Z"}} | extra
    with pytest.raises(ValueError, match="mon"):
        router(_monitor_config(tmp_path, criteria={"mon": item}))


# FIX 081 round 2, point 5: MSC.339(91), ch. 14, para. 2.2.1.3 (page 7) requires
# 30 min where the tanker is not fitted with inert gas or not required to use it.
def test_fss_duration_note_states_both_thirty_minute_conditions():
    for basis in ("cargo_deck_area", "largest_tank_section", "largest_monitor_area"):
        criterion = get_criterion("fss_deck_foam_" + basis)
        note = " ".join(criterion.citation.note.split())
        assert criterion.discharge_time_min == 20
        assert "2.2.1.3" in note and "30 min" in note
        assert "not fitted with an inert gas installation" in note
        assert "not required to use an inert gas system" in note
        assert "20 min here assumes both" in note


# FIX 081 round 3, point 1: YAML reads 1 and "1" as two keys. Both used to
# become criterion "1", so a protected area naming the tank criterion (1) got
# the monitor criterion ("1"): 1250 L/min, 37.5 L/min and 750 L passed a
# 1000-1500 L/min, 45 L/min proportioner, where the tank criterion needs
# 300 x 6 = 1800 L/min and 1800 x 0.03 = 54 L/min, and fails.
def _mixed_key_config(tmp_path, area_key):
    from dataclasses import asdict

    tank = asdict(get_criterion("fss_deck_foam_largest_tank_section"))
    monitor = asdict(get_criterion("fss_deck_foam_largest_monitor_area"))
    del tank["key"], monitor["key"]
    text = yaml.safe_dump({"criteria": {1: tank, "1": monitor}})
    criteria = yaml.safe_load(text)["criteria"]
    assert set(criteria) == {1, "1"}
    cfg = _monitor_config(tmp_path, criteria=criteria)
    settings = cfg["foam_system_sizing"]
    settings["protected_areas"][0]["criterion"] = area_key
    settings["proportioner"].update(max_solution_flow_lpm=1500.0, max_concentrate_flow_lpm=45.0)
    return cfg


@pytest.mark.parametrize("area_key", [1, "1"])
def test_inline_criteria_refuse_non_text_keys(tmp_path, area_key):
    with pytest.raises(ValueError, match="criteria key must be text, got 1"):
        router(_mixed_key_config(tmp_path, area_key))


@pytest.mark.parametrize("area_key", [1, None, 1.0, True])
def test_area_criterion_reference_must_be_text(tmp_path, area_key):
    from dataclasses import asdict

    item = asdict(get_criterion("fss_deck_foam_largest_monitor_area"))
    del item["key"]
    cfg = _monitor_config(tmp_path, criteria={"1": item})
    cfg["foam_system_sizing"]["protected_areas"][0]["criterion"] = area_key
    with pytest.raises(ValueError, match="criterion must be a text key"):
        router(cfg)


def test_text_key_one_selects_its_own_criterion(tmp_path):
    from dataclasses import asdict

    tank = asdict(get_criterion("fss_deck_foam_largest_tank_section"))
    del tank["key"]
    cfg = _mixed_key_config(tmp_path, "1")
    cfg["foam_system_sizing"]["criteria"] = {"1": tank}
    out = router(cfg)["foam_system_sizing"]
    assert out["demand"]["design_solution_flow_lpm"] == pytest.approx(1800)
    assert out["concentrate_result"]["total_concentrate_l"] == pytest.approx(1080)
    prop = out["proportioner_result"]
    assert prop["solution_flow_ok"] is False and prop["concentrate_flow_ok"] is False
    assert prop["ok"] is False
