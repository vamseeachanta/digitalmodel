# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Mooring chain coefficient catalogue, properties and case generator (#7303).

Spot values are checked against the cited sources:
- R4 breaking load 84 mm = 7,208 kN: DNVGL-OS-E302 (July 2018) Table 1, p. 30,
  as worked in llm-wiki concept "mooring-fatigue-and-code-variation", step 3.
- ORQ breaking load 84 mm = 5,550 kN: API Spec 2F (6th ed., 1997) p. 6, same page.
- Proof load coefficients: DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C1, p. 22.
- Mass 0.0199 / 0.0219 d^2 kg/m and EA 85.4 / 101.0 d^2 kN: Orcina OrcaFlex
  help, "Chain" and "Chain: Mechanical properties".
"""

import json
import math
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.data_systems import mooring_chain_cases as chain
from digitalmodel.solvers.orcaflex.modular_generator.schema.mooring import MooringSegment

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/mooring_chain"


def rows():
    return catalogues.load_mooring_chain(DIRECTORY)


def test_catalogue_loads_with_a_citation_per_row():
    loaded = rows()
    assert len(loaded) == 16
    for row in loaded:
        assert row["status"] == "cited"
        assert row["citation"]["source_class"] in {"standard_values", "manufacturer_catalogue"}
    ids = {row["id"] for row in loaded}
    assert "dnvgl-os-e302-2018-t1-break-r4" in ids
    assert "api-2f-1997-break-orq" in ids


def test_breaking_load_spot_values_match_the_sources():
    r4 = chain.chain_properties("R4", 84.0, "studless")
    assert r4["breaking_load_kn"] == pytest.approx(7208, abs=0.5)
    orq = chain.chain_properties("ORQ", 84.0, "studless")
    assert orq["breaking_load_kn"] == pytest.approx(5550, abs=0.5)
    assert "DNVGL-OS-E302" in r4["sources"]["breaking_load_kn"]
    assert "Table 1" in r4["sources"]["breaking_load_kn"]


def test_proof_load_table_c1_values():
    loaded = {(r["grade"], r["construction"]): r["coefficient"]
              for r in rows() if r["property"] == "proof_load"}
    assert loaded[("R3", "studlink")] == 0.0156
    assert loaded[("R4S", "studlink")] == 0.0240
    assert loaded[("R5", "studless")] == 0.0223
    assert len(loaded) == 10
    p = chain.chain_properties("R4", 76.0, "studless")["proof_load_kn"]
    assert p == pytest.approx(0.0192 * 76**2 * (44 - 0.08 * 76))


def test_mass_and_stiffness_by_construction():
    studless = chain.chain_properties("R4", 100.0, "studless")
    studlink = chain.chain_properties("R4", 100.0, "studlink")
    assert studless["mass_in_air_kg_per_m"] == pytest.approx(199.0)
    assert studlink["mass_in_air_kg_per_m"] == pytest.approx(219.0)
    assert studless["axial_stiffness_kn"] == pytest.approx(854_000.0)
    assert studlink["axial_stiffness_kn"] == pytest.approx(1_010_000.0)


def test_uncited_breaking_load_is_not_established():
    props = chain.chain_properties("R3", 76.0, "studlink")
    assert props["breaking_load_kn"] is None
    assert "not established" in props["sources"]["breaking_load_kn"]
    assert props["proof_load_kn"] == pytest.approx(0.0156 * 76**2 * (44 - 0.08 * 76))


def test_proof_load_below_breaking_load_for_r4():
    for construction in ("studless", "studlink"):
        props = chain.chain_properties("R4", 120.0, construction)
        assert props["proof_load_kn"] < props["breaking_load_kn"]


@pytest.mark.parametrize("grade, diameter, construction", [
    ("R7", 76.0, "studless"), ("R4", -1.0, "studless"), ("R4", math.nan, "studless"),
    ("R4", 76.0, "stud"), ("R4", True, "studless"),
])
def test_bad_inputs_are_refused(grade, diameter, construction):
    with pytest.raises(ValueError):
        chain.chain_properties(grade, diameter, construction)


def test_worked_matrix_case_count_and_spec_shape():
    cases = chain.expand_cases(
        water_depths_m=[500.0, 1000.0, 1500.0],
        diameters_mm=[76.0, 102.0, 127.0],
        grades=["R4"],
        constructions=["studless", "studlink"],
        line_length_m=[2000.0],
    )
    assert len(cases) == 18
    first = cases[0]
    assert tuple(first) == chain.CASE_SCHEMA
    assert first["case_id"] == "wd500-r4-studless-d76-l2000"
    assert first["environment"] == {"water_depth_m": 500.0}
    assert first["soil"] is None
    assert first["materials"]["breaking_load_kn"] == pytest.approx(
        0.0274 * 76**2 * (44 - 0.08 * 76))
    assert len({c["case_id"] for c in cases}) == 18


def test_modular_generator_segment_validates():
    (case,) = chain.expand_cases(water_depths_m=[1000.0], diameters_mm=[84.0],
                                 grades=["R4"], constructions=["studless"],
                                 line_length_m=[1500.0])
    segment = chain.to_modular_segment(case)
    model = MooringSegment(**segment)
    assert model.diameter == pytest.approx(0.084)
    assert model.breaking_load == pytest.approx(7208, abs=0.5)
    assert model.axial_stiffness == pytest.approx(85.4 * 84**2)


def test_modular_segment_refused_without_an_established_breaking_load():
    (case,) = chain.expand_cases(water_depths_m=[1000.0], diameters_mm=[84.0],
                                 grades=["R3"], constructions=["studless"],
                                 line_length_m=[1500.0])
    with pytest.raises(ValueError, match="not established"):
        chain.to_modular_segment(case)


def test_synthetic_rows_refused_by_default(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    data["records"][0]["status"] = "synthetic"
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_mooring_chain(directory)


def test_formula_must_match_property(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["property"] == "mass_in_air")
    row["formula"] = "c_d2_44_minus_0p08d"
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError, match="formula"):
        catalogues.load_mooring_chain(directory)
