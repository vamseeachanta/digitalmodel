# ABOUTME: Golden tests for the canonical material-grade matrix — published
# ABOUTME: reference strengths, legacy back-compat adapters, and lookup behavior.
import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.materials import grades
from digitalmodel.materials import (
    GRADES,
    MaterialGrade,
    all_grades,
    by_standard,
    get,
    legacy_smts_psi_dict,
    legacy_smys_psi_dict,
    smts_mpa,
    smts_psi,
    smys_mpa,
    PSI_PER_MPA,
)


# API 5L 46th ed., 9.3.1 Table 6 (PSL1) / 9.3.2 Table 7 (PSL2), SI.
@pytest.mark.parametrize(
    "name, smys, smts_psl2, smts_psl1",
    [
        ("A25", 175.0, None, 310.0),
        ("A", 210.0, None, 335.0),
        ("B", 245.0, 415.0, 415.0),
        ("X42", 290.0, 415.0, 415.0),
        ("X46", 320.0, 435.0, 435.0),
        ("X52", 360.0, 460.0, 460.0),
        ("X56", 390.0, 490.0, 490.0),
        ("X60", 415.0, 520.0, 520.0),
        ("X65", 450.0, 535.0, 535.0),
        ("X70", 485.0, 570.0, 570.0),
        ("X80", 555.0, 625.0, None),
        ("X90", 625.0, 695.0, None),    # PSL2 only
        ("X100", 690.0, 760.0, None),
        ("X120", 830.0, 915.0, None),
    ],
)
def test_api_5l_published_values(name, smys, smts_psl2, smts_psl1):
    """API 5L 46th ed. (2018), Tables 6/7, SI yield/tensile columns.

    Independent published cross-check: UNIASEN, API 5L Pipe Specification,
    Mechanical Requirement tables, https://uniasen.com/standards/api-5l/,
    accessed 2026-10-21; its Specification section names the same edition.
    These literal answers do not derive from the grade lookup under test.
    Maintainer verification against the licensed standard remains pending.
    """
    g = get(name)
    assert g.standard == "API 5L"
    assert g.smys_mpa == smys
    assert g.smts_mpa == smts_psl2
    assert g.smts_psl1_mpa == smts_psl1
    assert g.E_mpa == 207_000.0
    # A PSL1 request requires a Table 6 entry.
    if smts_psl1 is not None:
        assert smts_mpa(name, psl="PSL1") == smts_psl1
    if smts_psl2 is None:
        with pytest.raises(ValueError, match="PSL2"):
            smts_mpa(name, psl="PSL2")
    else:
        assert smts_mpa(name, psl="PSL2") == smts_psl2


# --- Golden: IACS UR W11 hull steel -------------------------------------------
@pytest.mark.parametrize(
    "name, smys, smts, tough",
    [
        ("Grade A", 235.0, 400.0, "A"),
        ("Grade E", 235.0, 400.0, "E"),
        ("AH32", 315.0, 440.0, "A"),
        ("AH36", 355.0, 490.0, "A"),
        ("EH36", 355.0, 490.0, "E"),
        ("FH36", 355.0, 490.0, "F"),
        ("EH40", 390.0, 510.0, "E"),
    ],
)
def test_iacs_w11_published_values(name, smys, smts, tough):
    g = get(name)
    assert g.standard == "IACS UR W11"
    assert g.smys_mpa == smys
    assert g.smts_mpa == smts
    assert g.toughness_grade == tough
    assert g.E_mpa == 206_000.0


def test_hull_toughness_letter_does_not_change_strength():
    # The leading letter is the Charpy test-temperature class only.
    for level in (32, 36, 40):
        strengths = {
            (get(f"{t}H{level}").smys_mpa, get(f"{t}H{level}").smts_mpa)
            for t in ("A", "D", "E", "F")
        }
        assert len(strengths) == 1


# --- Golden: EN 10025-2 structural --------------------------------------------
@pytest.mark.parametrize(
    "name, smys, smts",
    # Issue #5999: Rm minima for 3 mm <= t <= 100 mm (yield for t <= 16 mm);
    # 430 / 510 MPa are the t < 3 mm minima. S420 is not an EN 10025-2 grade.
    [("S275", 275.0, 410.0), ("S355", 355.0, 470.0)],
)
def test_en_10025_published_values(name, smys, smts):
    g = get(name)
    assert g.standard == "EN 10025-2"
    assert g.smys_mpa == smys
    assert g.smts_mpa == smts
    assert g.E_mpa == 210_000.0


@pytest.mark.parametrize("bad", [
    math.nan, math.inf, None, True, False, "invalid", "", 0, -1, 1e308,
])
def test_en_registry_rejects_unknown_names_and_strength_overrides(bad):
    with pytest.raises(ValueError, match="name"):
        grades._en(bad)
    with pytest.raises(TypeError):
        grades._en("S275", 275.0, bad)


def test_s355_validation_row_matches_registry():
    document = (
        Path(__file__).resolve().parents[2]
        / "docs/domains/materials/grade-matrix-validation-2026-06-28.md"
    ).read_text(encoding="utf-8")
    grade = get("S355")
    rows = [line for line in document.splitlines() if line.startswith("| S355 |")]
    assert rows == [
        f"| S355 | {grade.smys_mpa:g} | {grade.smts_mpa:g} | "
        f"{grade.standard}, 3.000 mm ≤ t ≤ 16.000 mm |"
    ]


def test_s420_cannot_default_to_part_two():
    assert grades._en("S420").standard == "EN 10025-3/-4 (unresolved)"


def test_s420_keeps_assumed_pair_with_unresolved_product_standard():
    """S420N is EN 10025-3 and S420M is EN 10025-4; the suffix is not stored.

    The 420 / 520 MPa pair is preserved as an assumption; neither structured
    field may claim EN 10025-2.
    """
    g = get("S420")
    assert (g.smys_mpa, g.smts_mpa, g.E_mpa) == (420.0, 520.0, 210_000.0)
    assert g.standard == "EN 10025-3/-4 (unresolved)"
    for text in (g.standard, g.source):
        assert "10025-2" not in text
    for family in ("EN 10025-3", "EN 10025-4", "S420N", "S420M", "unresolved"):
        assert family in g.source
    assert "assumed" in g.notes.lower()
    assert [x.name for x in by_standard("EN 10025-2")] == ["S275", "S355"]


@pytest.mark.parametrize("name, smts", [("S275", 410.0), ("S355", 470.0)])
def test_en_10025_tensile_minimum_band_is_cited(name, smts):
    """Issue #5999: the cited band must be the one the tensile value belongs to."""
    g = get(name)
    assert "3 mm <= t <= 16 mm" in g.source
    assert smts_mpa(name) == smts
    assert smts_mpa(name, psl="PSL1") == smts  # PSL is ignored for non-API grades
    assert smts_psi(name) == pytest.approx(smts * PSI_PER_MPA, rel=1e-12, abs=0)


@pytest.mark.parametrize("name", [np.str_("S355"), " s355 ", "s355"])
def test_en_10025_lookup_variants_return_corrected_value(name):
    assert smts_mpa(name) == 470.0
    assert smys_mpa(name) == 355.0


# --- Back-compat: adapters reproduce the live legacy FFS dicts exactly ---------
def test_legacy_smys_psi_matches_corroded_pipe():
    from digitalmodel.asset_integrity.corroded_pipe import SMYS_PSI

    assert legacy_smys_psi_dict() == SMYS_PSI


def test_legacy_smts_psi_matches_dnv_rp_f101():
    from digitalmodel.asset_integrity.dnv_rp_f101 import SMTS_PSI

    assert legacy_smts_psi_dict() == SMTS_PSI


# --- Lookup behavior ----------------------------------------------------------
def test_iso_designation_alias_resolves():
    assert get("L360").name == "X52"
    assert get("l485").name == "X70"


def test_api_a_and_hull_grade_a_do_not_collide():
    assert get("A").standard == "API 5L"          # API 5L Grade A (210 MPa)
    assert get("Grade A").standard == "IACS UR W11"  # hull NS A (235 MPa)
    assert get("A").smys_mpa != get("Grade A").smys_mpa


def test_get_is_case_insensitive():
    assert get("x52") is get("X52")
    assert get("ah36") is get("AH36")


def test_get_unknown_raises():
    with pytest.raises(KeyError):
        get("ZZ999")


# --- psi conversions ----------------------------------------------------------
def test_psi_properties():
    g = get("X52")
    assert math.isclose(g.smys_psi, 360.0 * PSI_PER_MPA, rel_tol=1e-9)
    assert math.isclose(g.smts_psi, 460.0 * PSI_PER_MPA, rel_tol=1e-9)


# --- Registry integrity -------------------------------------------------------
def test_registry_completeness():
    # 14 API 5L + 4 hull NS + 12 hull HS + 3 EN + 5 A312 + 2 A790 = 40 grades.
    assert len(GRADES) == 40
    assert len(by_standard("API 5L")) == 14
    assert len(by_standard("IACS")) == 16
    assert len(by_standard("EN 10025")) == 3
    assert len(by_standard("ASTM A312")) == 5
    assert len(by_standard("ASTM A790")) == 2
    assert all(g.material_class == "ferritic"
               for g in all_grades() if g.standard not in ("ASTM A312", "ASTM A790"))
    assert all(isinstance(g, MaterialGrade) for g in all_grades())


def test_every_record_has_a_source():
    assert all(g.source for g in all_grades())


@pytest.mark.parametrize(
    "name", [np.int32(420), np.int64(355), float("nan"), np.float64("nan"), None]
)
def test_non_string_grade_names_raise_instead_of_returning_a_value(name):
    """Unusual inputs (NumPy integers, NaN, a missing value) never yield SMTS."""
    for query in (smts_mpa, smys_mpa):
        with pytest.raises((AttributeError, KeyError, TypeError)):
            query(name)


def test_materials_package_does_not_export_superseded_grade_tables():
    import digitalmodel.materials as materials

    retired = {
        "legacy_smys_table_mpa",
        "legacy_pipe_db_grades_mpa",
        "legacy_pipe_db_grades_pa",
        "legacy_riser_pipe_grades_mpa",
        "legacy_pipeline_material_library_mpa",
    }
    assert retired.isdisjoint(vars(materials))
    assert retired.isdisjoint(materials.__all__)


def test_former_legacy_table_consumers_import_and_use_canonical_x52():
    """The five retired exports had these consumers (#1089 map rows 3-7)."""
    from digitalmodel.asset_integrity.pipeline_skill import SMYS_TABLE
    from digitalmodel.data_systems.data_procurement.riser.database_clients.pipe_db_client import (
        PipeSpecificationClient,
    )
    from digitalmodel.orcaflex.riser_config import PIPE_GRADES
    from digitalmodel.structural.analysis.wall_thickness_parametric import API_5L_GRADES
    from digitalmodel.subsea.pipeline.pipeline_pressure import MATERIAL_LIBRARY

    # Canonical X52: ISO L360 yield 360 MPa, PSL2 tensile 460 MPa.
    assert SMYS_TABLE["X52"] == 360.0
    assert PipeSpecificationClient.API_5L_GRADES["X52"] == {
        "yield_strength": 360.0,
        "tensile_strength": 460.0,
    }
    assert API_5L_GRADES["X52"] == {"smys": 360.0e6, "smts": 460.0e6}
    assert (PIPE_GRADES["X52"]["smys_mpa"], PIPE_GRADES["X52"]["smts_mpa"]) == (360.0, 460.0)
    assert (MATERIAL_LIBRARY["X52"].SMYS, MATERIAL_LIBRARY["X52"].SMTS) == (360.0, 460.0)
