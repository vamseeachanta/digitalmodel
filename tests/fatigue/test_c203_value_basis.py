"""Edition labels for the S-N values verified against DNV-RP-C203."""
from pathlib import Path

import pytest
import yaml

from digitalmodel.fatigue.fatigue_reporting import (
    FatigueCheckLocation,
    FatigueReport,
    generate_report,
    report_to_dict,
    report_to_markdown,
)
from digitalmodel.parametric.refresh import STANDARDS
from digitalmodel.riser_fatigue import TouchdownFatigueResult

ROOT = Path(__file__).resolve().parents[2]


@pytest.mark.parametrize("report", [FatigueReport(), generate_report([])])
def test_report_names_verified_edition(report):
    assert "October 2011" in report_to_markdown(report)
    assert "October 2011" in report_to_dict(report)["standard"]


@pytest.mark.parametrize("constructor", [FatigueReport, generate_report])
@pytest.mark.parametrize(
    "curves", [("Project-specific",), ("DNV D air", "Project-specific")],
    ids=["custom", "mixed"],
)
def test_report_preserves_explicit_standard(constructor, curves):
    standard = "DNV-RP-C203 (2021)"
    locations = [FatigueCheckLocation(location_id=curve, sn_curve=curve) for curve in curves]
    report = constructor(locations=locations, standard=standard)
    assert report_to_dict(report)["standard"] == standard
    assert "October 2011" not in report_to_markdown(report)


def test_touchdown_names_verified_edition():
    assert "October 2011" in TouchdownFatigueResult().standard


def test_touchdown_preserves_recorded_standard():
    recorded = "DNV-RP-C203 (2021) + DNV-OS-F201 (DFF)"
    assert TouchdownFatigueResult(standard=recorded).standard == recorded


@pytest.mark.parametrize("workflow", ["mooring_fatigue", "spectral_fatigue", "riser_fatigue"])
def test_atlas_c203_value_basis(workflow):
    assert {"id": "DNV-RP-C203", "edition": "2011-10"} in STANDARDS[workflow]


def test_structural_fatigue_manifest_edition():
    manifest = ROOT / "src/digitalmodel/structural/fatigue/manifest.yaml"
    standard = yaml.safe_load(manifest.read_text(encoding="utf-8"))["primary_standard"]
    assert standard["id"] == "DNV-RP-C203"
    assert standard["edition"] == "2011-10"


@pytest.mark.parametrize("name", [
    "fatigue-scr-touchdown", "fatigue-pipeline-girth-weld", "spectral-fatigue-dnv-rp-c203",
])
def test_example_names_verified_edition(name):
    example = ROOT / "examples/reporting" / f"{name}.yaml"
    report = yaml.safe_load(example.read_text(encoding="utf-8"))
    assert "October 2011" in report["methodology"]["standard"]


@pytest.mark.parametrize(("document", "label"), [
    ("src/digitalmodel/structural/fatigue/sn_curves.py", "DNV-RP-C203 (October 2011) T rows"),
    ("docs/domains/viv/VIV_ANALYSIS_IMPLEMENTATION.md", "**DNV-RP-C203** (October 2011)"),
])
def test_documented_curve_basis(document, label):
    assert label in (ROOT / document).read_text(encoding="utf-8")


@pytest.mark.parametrize("constructor", [FatigueReport, generate_report])
@pytest.mark.parametrize("curves", [
    (), ("Custom",), ("DNV-RP-C203:D:air", "Custom"),
    ("DNV-RP-C203:unknown:air",), ("IIW:FAT90:air",), ("",),
])
def test_default_report_does_not_verify_unidentified_curves(constructor, curves):
    locations = [FatigueCheckLocation(location_id=str(i), sn_curve=curve)
                 for i, curve in enumerate(curves)]
    report = constructor(locations=locations)
    assert report.standard == "DNV-RP-C203 (October 2011) S-N tables"
    assert "verified" not in report_to_markdown(report)
    assert "verified" not in report_to_dict(report)["standard"]


@pytest.mark.parametrize("constructor", [FatigueReport, generate_report])
def test_default_report_verifies_only_identified_c203_library_curves(constructor):
    locations = [FatigueCheckLocation(location_id=curve, sn_curve=curve) for curve in
                 ("DNV-RP-C203:D:air", "DNV-RP-C203:E:seawater_cp")]
    report = constructor(locations=locations)
    assert report.standard.startswith("DNV-RP-C203 (October 2011) S-N tables")
    assert "S-N library values verified against the October 2011 edition" in report.standard


def test_tubular_comment_references_tables_without_repeating_coefficients():
    source = (ROOT / "src/digitalmodel/structural/fatigue/sn_curves.py").read_text()
    comment = source.split("# Tubular joints with SCF integration:", 1)[1].split(
        "DNVGL_RP_C203_CURVES =", 1)[0]
    assert "Tables 2-1 and 2-2" in comment
    assert "log N =" not in comment
