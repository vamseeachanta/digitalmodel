# ABOUTME: Tests for the wall_thickness_compare engine route + packaged calc note.
# ABOUTME: Verifies multi-code comparison runs, ranks, and emits MD/JSON artifacts.

import json

import numpy as np
import pytest

from digitalmodel.structural.analysis.wall_thickness_compare_workflow import (
    build_compare_note,
    run_wall_thickness_compare,
)
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    DesignFactors,
    DesignLoads,
    PipeGeometry,
    PipeMaterial,
    WallThicknessAnalyzer,
    wall_tolerance_os_f101_2005,
)
from digitalmodel.structural.analysis.wall_thickness_comparison import (
    CodeComparisonResult,
    _build_comparison_html,
    compare_codes,
)


def _cfg(output_dir):
    return {
        "wall_thickness_compare": {
            "label": "test_pipeline",
            "output_dir": str(output_dir),
            "safety_class": "medium",
            "codes": ["DNV-ST-F101", "API-RP-1111", "PD-8010-2"],
            "geometry": {
                "outer_diameter": 0.3239,
                "wall_thickness": 0.0191,
                "corrosion_allowance": 0.003,
            },
            "material": {"grade": "X65", "smys": 448e6, "smts": 531e6},
            "loads": {
                "internal_pressure": 25e6,
                "external_pressure": 15e6,
                "bending_moment": 120e3,
                "effective_tension": 800e3,
            },
        }
    }


def test_run_compare_emits_artifacts(tmp_path):
    cfg = _cfg(tmp_path)
    out = run_wall_thickness_compare(cfg)
    result = out["wall_thickness_compare"]["result"]

    assert result["overall_status"] in {"PASS", "FAIL"}
    assert result["governing_code"] is not None
    assert len(result["codes"]) == 3

    md = tmp_path / "test_pipeline_calcnote.md"
    js = tmp_path / "test_pipeline_results.json"
    html = tmp_path / "test_pipeline_calcnote.html"
    assert md.exists() and js.exists() and html.exists()

    saved = json.loads(js.read_text())
    assert saved["governing_code"] == result["governing_code"]


def test_run_compare_deterministic(tmp_path):
    r1 = run_wall_thickness_compare(_cfg(tmp_path / "a"))["wall_thickness_compare"]["result"]
    r2 = run_wall_thickness_compare(_cfg(tmp_path / "b"))["wall_thickness_compare"]["result"]
    assert r1 == r2


def test_compare_note_contains_matrix():
    geometry = PipeGeometry(outer_diameter=0.3239, wall_thickness=0.0191)
    material = PipeMaterial(grade="X65", smys=448e6, smts=531e6)
    loads = DesignLoads(internal_pressure=25e6, external_pressure=15e6)
    codes = [DesignCode.DNV_ST_F101, DesignCode.API_RP_1111, DesignCode.PD_8010_2]
    results = compare_codes(geometry, material, loads, codes, DesignFactors())

    note = build_compare_note(geometry, material, loads, results, "Test")
    assert "Code x check utilisation matrix" in note
    assert "DNV-ST-F101" in note
    assert "API-RP-1111" in note
    assert "PD-8010-2" in note


@pytest.fixture
def case(tmp_path):
    return dict(
        geometry=dict(outer_diameter=0.4, wall_thickness=0.02),
        material=dict(grade="synthetic", smys=450e6, smts=530e6),
        loads=dict(internal_pressure=40.5e6),
        codes=["ASME-B31.8"],
        output_dir=str(tmp_path),
    )


def compare(case):
    run_wall_thickness_compare({"wall_thickness_compare": case})
    return case["result"]


@pytest.mark.parametrize("section, field, value", [
    ("geometry", "outer_diameter", True),
    ("geometry", "fabrication_tolerance", np.bool_(False)),
    ("material", "youngs_modulus", True),
    ("material", "poissons_ratio", False),
    ("loads", "internal_pressure", np.array(False)),
])
def test_boolean_is_not_a_measurement(case, section, field, value):
    case[section][field] = value
    # PipeGeometry names the field by its label (#8970): "Outer diameter".
    with pytest.raises(TypeError, match="(?i)" + field.replace("_", "[ _]")):
        compare(case)


def test_unsigned_pressures_do_not_wrap(case):
    loads = DesignLoads(np.uint32(1_000_000), np.uint32(5_000_000))
    assert loads.net_internal_pressure == 0  # max(1 - 5, 0) MPa
    case["loads"] = {"internal_pressure": np.uint32(1_000_000),
                     "external_pressure": np.uint32(5_000_000)}
    result = compare(case)
    # Barlow resistance = 2 * 450 * .020 * .72 / .4 = 32.4 MPa.
    assert result["codes"][0]["checks"]["burst"] == pytest.approx(-4 / 32.4)
    assert result["overall_status"] == "PASS"


@pytest.mark.parametrize("wall", [0.0005, 0.00075])
def test_welded_tolerance_must_leave_wall(wall):
    # A 0.750 mm deduction leaves -0.250 mm or zero.
    with pytest.raises(ValueError, match="tolerance"):
        wall_tolerance_os_f101_2005(wall, "uo")


@pytest.mark.parametrize("field, value", [
    ("safety_class", None), ("safety_class", "normal"), ("codes", None),
])
def test_invalid_comparison_selectors(case, field, value):
    case[field] = value
    with pytest.raises(ValueError, match=field):
        compare(case)


def test_invalid_direct_selectors(case):
    geometry = PipeGeometry(**case["geometry"])
    with pytest.raises(ValueError, match="FabricationType"):
        PipeMaterial(**case["material"], fabrication_type=None)
    with pytest.raises(ValueError, match="SafetyClass"):
        DesignFactors(None)
    with pytest.raises(ValueError, match="DesignCode"):
        WallThicknessAnalyzer(geometry, PipeMaterial(**case["material"]),
                              DesignLoads(), DesignFactors(), None)


@pytest.mark.parametrize("loads", [None, {}, {"internal_presure": 40.5e6},
                                   {"internal_pressure": 0, "tension": 1e8}])
def test_do_not_default_unrecognised_or_empty_loads_to_zero(case, loads):
    case["loads"] = loads
    with pytest.raises((ValueError, TypeError), match="loads|internal_presure|tension"):
        compare(case)
    assert "result" not in case


def test_load_control_and_report_verdict(case):
    # Barlow resistance above. An omitted is_safe flag cannot turn 1.25 into PASS.
    assert compare(case)["envelope_max_utilisation"] == pytest.approx(40.5 / 32.4)
    row = CodeComparisonResult(DesignCode.ASME_B31_8, "B31.8", {"burst": 1.25},
                               governing_check="burst", max_utilisation=1.25)
    note = build_compare_note(PipeGeometry(**case["geometry"]), PipeMaterial(**case["material"]),
                              DesignLoads(**case["loads"]), [row], "Burst")
    assert "**Overall status:** FAIL" in note
    assert "| B31.8 | burst | 1.250 | FAIL |" in note


@pytest.mark.parametrize("value", [True, False])
def test_boolean_utilisation_cannot_pass(case, value):
    row = CodeComparisonResult(DesignCode.ASME_B31_8, "B31.8", {"burst": value},
                               max_utilisation=value)
    with pytest.raises(TypeError, match="utilisation"):
        build_compare_note(PipeGeometry(**case["geometry"]), PipeMaterial(**case["material"]),
                           DesignLoads(**case["loads"]), [row], "Burst")


def test_compare_code_value_matches_enum(case):
    result, = compare_codes(PipeGeometry(**case["geometry"]), PipeMaterial(**case["material"]),
                            DesignLoads(**case["loads"]), case["codes"])
    assert result.code is DesignCode.ASME_B31_8
    assert result.max_utilisation == pytest.approx(40.5 / 32.4)


def test_riser_zone_in_both_reports(case, tmp_path):
    case.update(zone="riser", codes=["API-RP-1111"], loads={"internal_pressure": 30e6})
    result = compare(case)
    # API RP 1111 burst branch, D/t = 20. Riser factor = .75 * .80.
    resistance = 0.6 * 0.9 * (450 + 530) * 0.02 / (0.4 - 0.02)
    assert result["envelope_max_utilisation"] == pytest.approx(30 / resistance)
    assert result["overall_status"] == "FAIL"
    assert "1.077</td>" in (tmp_path / "pipeline_multicode_calcnote.html").read_text()


def _rows(missing, check=1.25):
    passing = CodeComparisonResult(DesignCode.ASME_B31_8, "A", {"burst": 0.8},
                                   governing_check="burst", max_utilisation=0.8)
    overloaded = CodeComparisonResult(DesignCode.API_RP_1111, "B", {"burst": check},
                                      max_utilisation=missing)
    return [passing, overloaded]


def _reports(case, rows):
    args = (PipeGeometry(**case["geometry"]), PipeMaterial(**case["material"]),
            DesignLoads(**case["loads"]))
    return build_compare_note(*args, rows, "Burst"), _build_comparison_html(*args, rows, "Burst")


@pytest.mark.parametrize("missing", [None, float("nan"), np.float32("nan")])
def test_overloaded_row_with_missing_maximum_governs(case, missing):
    # Review round 2, point 1: B's only check is 1.25 > 1, so B fails and governs.
    note, html = _reports(case, _rows(missing))
    assert "**Overall status:** FAIL" in note
    assert "B governs at utilisation 1.250 (check `burst`)" in note
    assert "| B | burst | 1.250 | FAIL |" in note
    assert "nan" not in html.lower()
    # Plot scale: y_max = 1.2 x 1.25 = 1.5, plot height 200: A 0.8 -> 106.67, B -> 166.67.
    assert 'height="166.66666666666669" fill="#c62828"' in html
    assert 'height="106.66666666666667" fill="#1f77b4"' in html
    assert "<td>1.250</td>\n            <td>burst</td>\n            <td class=\"fail\">FAIL" in html


def test_maximum_below_a_check_does_not_hide_it(case):
    rows = _rows(0.5)
    note, _ = _reports(case, rows)
    assert "B governs at utilisation 1.250" in note


@pytest.mark.parametrize("value, line", [
    (np.int32(2), "| B | burst | 2.000 | FAIL |"),
    (np.float32(1.25), "| B | burst | 1.250 | FAIL |"),
    # 1 is within the limit, and the missing maximum leaves the row unevaluated.
    (np.int64(1), "| B | burst | not evaluated | NOT EVALUATED |"),
])
def test_numpy_utilisations_are_numbers(case, value, line):
    note, _ = _reports(case, _rows(None, check=value))
    assert line in note


def test_maximum_above_every_check_has_no_named_check(case):
    note, _ = _reports(case, _rows(2.0))
    assert "B governs at utilisation 2.000 (check `not evaluated`)" in note


@pytest.mark.parametrize("value", [np.timedelta64(2, "s"), np.datetime64("2026-01-01"),
                                   1 + 0j, "1.25", np.ma.masked, np.bool_(True)])
def test_non_real_utilisations_are_refused(case, value):
    with pytest.raises(TypeError, match="utilisation"):
        _reports(case, _rows(value))


def test_infinite_utilisation_is_drawn_inside_the_plot(case):
    note, html = _reports(case, _rows(None, check=float("inf")))
    assert "| B | burst | inf | FAIL |" in note
    # Finite scale: y_max = max(1.25 x 1.2, 1.1) = 1.5; B is clipped to the plot height 200.
    assert 'height="200.0" fill="#c62828"' in html
