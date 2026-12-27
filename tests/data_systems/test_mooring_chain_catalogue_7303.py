# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Mooring chain coefficient catalogue, properties and case generator (#7303).

Spot values are checked against the cited sources:
- R4 breaking load 84 mm = 7,208 kN: DNV-OS-E302 (Oct 2008) Ch.2 Sec.2
  Table C1, p. 22 (0.0274 * 7056 * 37.28 = 7,207.51 kN).
- ORQ breaking load 84 mm = 5,550 kN: API Spec 2F (6th ed., 1997) p. 6, as
  worked in llm-wiki concept "mooring-fatigue-and-code-variation", step 3.
- Proof and breaking load coefficients: DNV-OS-E302 (Oct 2008) Ch.2 Sec.2
  Table C1, p. 22.
- Mass 0.0199 / 0.0219 d^2 kg/m and EA 85.4 / 101.0 d^2 kN: Orcina OrcaFlex
  help, "Chain" and "Chain: Mechanical properties".
"""

import json
import math
import shutil
from pathlib import Path

import numpy as np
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
    assert len(loaded) == 20  # 6 breaking + 10 proof + 2 mass + 2 EA
    for row in loaded:
        assert row["status"] == "cited"
        assert row["citation"]["source_class"] in {"standard_values", "manufacturer_catalogue"}
    ids = {row["id"] for row in loaded}
    assert "dnv-os-e302-2008-c1-break-r4" in ids
    assert "api-2f-1997-break-orq" in ids


def test_breaking_load_spot_values_match_the_sources():
    r4 = chain.chain_properties("R4", 84.0, "studless")
    assert r4["breaking_load_kn"] == pytest.approx(7208, abs=0.5)
    orq = chain.chain_properties("ORQ", 84.0, "studless")
    assert orq["breaking_load_kn"] == pytest.approx(5550, abs=0.5)
    assert "DNV-OS-E302 (October 2008" in r4["sources"]["breaking_load_kn"]
    assert "Table C1" in r4["sources"]["breaking_load_kn"]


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


def test_uncited_proof_load_is_not_established():
    props = chain.chain_properties("ORQ", 76.0, "studlink")
    assert props["proof_load_kn"] is None
    assert "not established" in props["sources"]["proof_load_kn"]
    r3 = chain.chain_properties("R3", 76.0, "studlink")
    assert r3["proof_load_kn"] == pytest.approx(0.0156 * 76**2 * (44 - 0.08 * 76))


def test_proof_load_below_breaking_load_for_r4():
    for construction in ("studless", "studlink"):
        props = chain.chain_properties("R4", 120.0, construction)
        assert props["proof_load_kn"] < props["breaking_load_kn"]


@pytest.mark.parametrize("grade, diameter, construction", [
    ("R7", 76.0, "studless"), ("R4", -1.0, "studless"), ("R4", math.nan, "studless"),
    ("R4", 76.0, "stud"), ("R4", True, "studless"),
])
def test_bad_inputs_are_refused(grade, diameter, construction):
    with pytest.raises((TypeError, ValueError)):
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
    case["materials"]["breaking_load_kn"] = None
    case["materials"]["sources"]["breaking_load_kn"] = "not established: test"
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


# Follow-up to #7352 (after-merge read). Domain: d in [74, 210] mm, the sizes
# DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C2, p. 22 tabulates; the form
# c d^2 (44 - 0.08 d) rises up to d = 2*44/(3*0.08) = 366.7 mm and is zero at 550 mm.

@pytest.mark.parametrize("diameter", [550.0, 600.0, 366.67, 0.084, 73.99, 210.01])
def test_diameter_outside_the_tabulated_sizes_is_refused(diameter):
    with pytest.raises(ValueError, match=r"\[74.0, 210.0\]"):
        chain.chain_properties("R4", diameter, "studless")


def test_range_ends_are_accepted_and_breaking_load_rises():
    # 74 mm: 5476 * 38.08 = 208,526.08; 210 mm: 44,100 * 27.2 = 1,199,520.
    low = chain.chain_properties("R4", 74.0, "studless")["breaking_load_kn"]
    high = chain.chain_properties("R4", 210.0, "studless")["breaking_load_kn"]
    assert low == pytest.approx(0.0274 * 208_526.08)   # 5,713.61 kN
    assert high == pytest.approx(0.0274 * 1_199_520.0)  # 32,866.85 kN
    assert high > low


@pytest.mark.parametrize("diameter", [
    None, "84", math.inf, -0.0, np.bool_(True), np.timedelta64(84, "ns"),
    np.datetime64("2026-01-01"), 84 + 0j, np.ma.masked, np.nan,
])
def test_non_real_diameters_are_refused(diameter):
    with pytest.raises((TypeError, ValueError)):
        chain.chain_properties("R4", diameter, "studless")


@pytest.mark.parametrize("diameter", [np.int64(84), np.float32(84.0), np.array(84.0)])
def test_numpy_real_diameters_are_accepted(diameter):
    props = chain.chain_properties("R4", diameter, "studless")
    assert props["breaking_load_kn"] == pytest.approx(0.0274 * 263_047.68)


def test_numpy_integer_arrays_are_accepted():
    cases = chain.expand_cases(water_depths_m=np.arange(500, 1001, 500),
                               diameters_mm=np.array([84], dtype=np.int64),
                               grades=["R4"], constructions=["studless"],
                               line_length_m=[np.int32(1500)])
    assert [c["case_id"] for c in cases] == ["wd500-r4-studless-d84-l1500",
                                             "wd1000-r4-studless-d84-l1500"]


@pytest.mark.parametrize("field, values", [
    ("water_depths_m", [500.0, np.nan]), ("water_depths_m", [500.0, None]),
    ("water_depths_m", [500.0, True]), ("water_depths_m", np.array([1, 2], dtype="m8[s]")),
    ("water_depths_m", [500.0, 0.0]), ("water_depths_m", 500.0), ("water_depths_m", []),
    ("water_depths_m", [500 + 1j]), ("water_depths_m", np.ma.masked_array([500.0, 1.0], [0, 1])),
    ("diameters_mm", [84.0, 600.0]), ("line_length_m", ["2000"]),
])
def test_bad_case_ranges_are_refused(field, values):
    kwargs = dict(water_depths_m=[500.0], diameters_mm=[84.0], grades=["R4"],
                  constructions=["studless"], line_length_m=[2000.0])
    kwargs[field] = values
    with pytest.raises((TypeError, ValueError)):
        chain.expand_cases(**kwargs)


@pytest.mark.parametrize("field, values", [("grades", "R4"), ("constructions", "studless")])
def test_bare_string_grades_are_refused(field, values):
    kwargs = dict(water_depths_m=[500.0], diameters_mm=[84.0], grades=["R4"],
                  constructions=["studless"], line_length_m=[2000.0])
    kwargs[field] = values
    with pytest.raises(TypeError, match="list"):
        chain.expand_cases(**kwargs)


@pytest.mark.parametrize("depths, diameters", [
    ([500.0, 500.0], [76.0]), ([500.0], [76.0, 76.0]),
])
def test_duplicate_case_ids_are_refused(depths, diameters):
    with pytest.raises(ValueError, match="duplicate case_id"):
        chain.expand_cases(water_depths_m=depths, diameters_mm=diameters, grades=["R4"],
                           constructions=["studless"], line_length_m=[2000.0])


def test_close_values_get_distinct_case_ids():
    cases = chain.expand_cases(water_depths_m=[1_234_567.0], diameters_mm=[76.0, 76.0000001],
                               grades=["R4"], constructions=["studless"],
                               line_length_m=[2000.0])
    assert [c["case_id"] for c in cases] == [
        "wd1234567-r4-studless-d76-l2000", "wd1234567-r4-studless-d76.0000001-l2000"]


def test_breaking_load_table_c1_2008_for_every_dnv_grade():
    # DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C1, p. 22, breaking load row.
    # 84 mm: d^2 (44 - 0.08 d) = 7056 * 37.28 = 263,047.68.
    expected = {"R3": 5_865.963264, "R3S": 6_549.887232, "R4": 7_207.506432,
                "R4S": 7_996.649472, "R5": 8_417.52576}
    for grade, value in expected.items():
        props = chain.chain_properties(grade, 84.0, "studless")
        assert props["breaking_load_kn"] == pytest.approx(value, rel=1e-12)
        assert props["sources"]["breaking_load_kn"].startswith(
            "DNV-OS-E302 (October 2008, amended October 2009) Ch.2 Sec.2, p. 22, Table C1")
        assert props["proof_load_kn"] < props["breaking_load_kn"]


def test_modular_segment_refuses_a_grade_the_segment_schema_lacks():
    (case,) = chain.expand_cases(water_depths_m=[1000.0], diameters_mm=[84.0],
                                 grades=["ORQ"], constructions=["studless"],
                                 line_length_m=[1500.0])
    with pytest.raises(ValueError, match="MooringSegment grades"):
        chain.to_modular_segment(case)


@pytest.mark.parametrize("length", [np.nan, None, True, 0.0, np.timedelta64(5, "s")])
def test_modular_segment_length_is_checked(length):
    (case,) = chain.expand_cases(water_depths_m=[1000.0], diameters_mm=[84.0],
                                 grades=["R4"], constructions=["studless"],
                                 line_length_m=[1500.0])
    with pytest.raises((TypeError, ValueError), match="segment_length_m"):
        chain.to_modular_segment(case, length)


def test_row_diameter_range_is_applied(tmp_path):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["property"] == "mass_in_air"
               and r["construction"] == "studless")
    row["diameter_range_mm"] = [80.0, 100.0]
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    assert chain.chain_properties("R4", 90.0, "studless", directory)["mass_in_air_kg_per_m"] \
        == pytest.approx(0.0199 * 8100)
    with pytest.raises(ValueError, match=r"\[80.0, 100.0\]"):
        chain.chain_properties("R4", 76.0, "studless", directory)


def test_audit_diameter_change_requires_new_properties():
    case, = chain.expand_cases(water_depths_m=[500], diameters_mm=[100], grades=["R4"],
                               constructions=["studless"], line_length_m=[1000])
    case["geometry"]["nominal_diameter_mm"] = 84
    with pytest.raises(ValueError, match="diameter"):
        chain.to_modular_segment(case)


def test_audit_router_distinguishes_chain_constructions():
    from digitalmodel.solvers.orcaflex.modular_generator.routers.mooring_router import MooringRouter

    cases = chain.expand_cases(water_depths_m=[500], diameters_mm=[100], grades=["R4"],
                               constructions=["studless", "studlink"], line_length_m=[1000])
    segments = [MooringSegment(**chain.to_modular_segment(case)) for case in cases]
    router = MooringRouter()
    # Orcina Chain mass coefficients at d = 0.1 m.
    for segment, mass in zip(segments, (0.199, 0.219)):
        props = router._segment_to_linetype(segment)["properties"]
        assert props["MassPerUnitLength"] == pytest.approx(mass)
    other = segments[0].model_copy(update={"chain_construction": "studlink"})
    assert router._linetype_name(segments[0]) != router._linetype_name(other)
