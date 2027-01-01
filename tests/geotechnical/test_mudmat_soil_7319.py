"""Mudmat soil profiles resolved from the geotechnical database (#7319)."""

from __future__ import annotations

import json
import shutil

import pytest

from digitalmodel.geotechnical.mudmat_soil import (
    MudmatSoilError,
    load_mudmat_soils,
    mudmat_soil,
)
from digitalmodel.geotechnical.mudmat_vhm import evaluate_case, expand_cases

# Caller input for these tests only; not a sourced value of the module.
GAMMA_W = 10.0
GAMMA_W_SOURCE = "test input"


def test_onsoy_values_come_from_their_database_rows():
    soils = load_mudmat_soils()
    onsoy = soils["onsoy_soft_clay_unit_ii"]
    su = onsoy.values["su_pa"]
    gamma = onsoy.values["total_unit_weight_n_per_m3"]
    # Gundersen et al. (2019), AIMS Geosciences 5(3): Eq 9a (su) and Sec 4.2 (unit weight).
    assert (su.row_id, su.value, su.locator) == ("P11", pytest.approx(15800.0), "Eq 9a")
    assert (gamma.row_id, gamma.value, gamma.locator) == ("P02", pytest.approx(16200.0), "Sec 4.2")


def test_mudmat_soil_gives_the_mudmat_input_dict_with_provenance():
    soil = mudmat_soil("onsoy_soft_clay_unit_ii", water_unit_weight_kn_m3=GAMMA_W,
                       water_unit_weight_source=GAMMA_W_SOURCE)
    assert soil["condition"] == "undrained"
    assert soil["undrained_shear_strength_kpa"] == pytest.approx(15.8)
    assert soil["submerged_unit_weight_kn_m3"] == pytest.approx(16.2 - GAMMA_W)
    assert soil["provenance"]["undrained_shear_strength_kpa"]["row_id"] == "P11"
    assert soil["provenance"]["water_unit_weight_kn_m3"]["source"] == GAMMA_W_SOURCE
    assert "su_below_5_m" in soil["gaps"]


def test_profiles_without_the_needed_values_are_refused_with_the_gap_named():
    with pytest.raises(MudmatSoilError, match="friction_angle_deg"):
        mudmat_soil("oysand_sandy_silt", water_unit_weight_kn_m3=GAMMA_W,
                    water_unit_weight_source=GAMMA_W_SOURCE)


@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), True, "10"])
def test_water_unit_weight_must_be_a_positive_number(bad):
    with pytest.raises(MudmatSoilError, match="water_unit_weight_kn_m3"):
        mudmat_soil("onsoy_soft_clay_unit_ii", water_unit_weight_kn_m3=bad,
                    water_unit_weight_source=GAMMA_W_SOURCE)


def test_water_unit_weight_needs_a_source():
    with pytest.raises(MudmatSoilError, match="source"):
        mudmat_soil("onsoy_soft_clay_unit_ii", water_unit_weight_kn_m3=GAMMA_W,
                    water_unit_weight_source=" ")


def test_water_heavier_than_soil_is_refused():
    with pytest.raises(MudmatSoilError, match="submerged"):
        mudmat_soil("onsoy_soft_clay_unit_ii", water_unit_weight_kn_m3=16.2,
                    water_unit_weight_source=GAMMA_W_SOURCE)


def test_unknown_soil_is_refused():
    with pytest.raises(MudmatSoilError, match="unknown"):
        mudmat_soil("nowhere", water_unit_weight_kn_m3=GAMMA_W,
                    water_unit_weight_source=GAMMA_W_SOURCE)


@pytest.mark.parametrize("sources, reason", [
    ("sources:", "sources"),
    ("sources:\n  S01:", "S01"),
    ("sources:\n  S01:\n    locators:", "locator.*P02"),
])
def test_blank_source_mappings_raise_dataset_error(tmp_path, sources, reason):
    from digitalmodel.geotechnical.mudmat_soil import DATA_DIR

    for name in ("data.json", "schema.json"):
        shutil.copy(DATA_DIR / name, tmp_path / name)
    (tmp_path / "sources.yml").write_text(sources, encoding="utf-8")
    with pytest.raises(MudmatSoilError, match=reason):
        load_mudmat_soils(tmp_path)


def test_a_row_outside_sources_yml_is_refused(tmp_path):
    from digitalmodel.geotechnical.mudmat_soil import DATA_DIR

    for name in ("data.json", "schema.json", "sources.yml"):
        shutil.copy(DATA_DIR / name, tmp_path / name)
    data = json.loads((tmp_path / "data.json").read_text(encoding="utf-8"))
    data["soils"][0]["parameters"]["su_pa"] = "P57"  # source S06, not listed
    (tmp_path / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(MudmatSoilError, match="S06"):
        load_mudmat_soils(tmp_path)


def test_worked_matrix_from_the_database_soil():
    soil = mudmat_soil("onsoy_soft_clay_unit_ii", water_unit_weight_kn_m3=GAMMA_W,
                       water_unit_weight_source=GAMMA_W_SOURCE)
    loads = [
        {"name": "v200", "vertical_kn": 200.0, "horizontal_kn": 20.0, "moment_knm": 50.0},
        {"name": "v400", "vertical_kn": 400.0, "horizontal_kn": 40.0, "moment_knm": 100.0},
    ]
    cases = expand_cases(widths_m=[4.0, 6.0], lengths_m=[6.0, 8.0], embedments_m=[0.0, 0.5],
                         soil_profiles=[soil], load_cases=loads)
    assert len(cases) == 2 * 2 * 2 * 1 * 2  # every B <= L here
    results = [evaluate_case(c) for c in cases]
    assert all(r["status"] in {"pass", "fail"} for r in results)
    assert cases[0]["soil"]["provenance"]["undrained_shear_strength_kpa"]["source_id"] == "S01"
