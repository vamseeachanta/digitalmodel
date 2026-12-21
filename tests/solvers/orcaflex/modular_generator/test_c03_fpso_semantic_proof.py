"""C03 generic FPSO forward proof (#1788). Offline YAML checks only."""

from pathlib import Path

import pytest
import yaml

from digitalmodel.solvers.orcaflex.format_converter import ModularToSingleConverter
from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator
from digitalmodel.solvers.orcaflex.modular_generator.builders.generic_builder import (
    _SKIP_GENERAL_KEYS,
)
from digitalmodel.solvers.orcaflex.semantic_diff import is_semantically_equivalent
from digitalmodel.solvers.orcaflex.yaml_utils import orcaflex_load
from digitalmodel.solvers.orcaflex.yaml_validator import validate_orcaflex_yaml

ROOT = Path(__file__).resolve().parents[4]
CASE = ROOT / "docs/domains/orcaflex/library/model_library/c03_turret_moored_fpso"
REFERENCE = CASE / "monolithic/C03 Turret moored FPSO.yml"
SECTIONS = "LineType, Length, TargetSegmentLength"
CONNECTIONS = (
    "Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
    "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo"
)
ATTACHMENTS = "AttachmentType, Attachmentx, Attachmenty, Attachmentz, AttachmentzRelativeTo"


@pytest.fixture(scope="module")
def output_dir(tmp_path_factory):
    """Use the actual master order, including both General contributions."""
    out = tmp_path_factory.mktemp("c03")
    generator = ModularModelGenerator(CASE / "spec.yml")
    assert generator.spec.is_generic()
    generator.generate(out)
    master = out / "master.yml"
    includes, _ = orcaflex_load(master)
    assert includes == [
        {"includefile": "includes/01_general.yml"},
        {"includefile": "includes/03_environment.yml"},
        {"includefile": "includes/20_generic_objects.yml"},
    ]
    native = out / "c03.yml"
    report = ModularToSingleConverter().convert(master, native)
    assert report.success and not report.warnings, report
    for path in (master, native):
        result = validate_orcaflex_yaml(path, strict_profile=True)
        assert result.valid, result.errors
    return out


@pytest.fixture(scope="module")
def generated(output_dir):
    model, _ = orcaflex_load(output_dir / "c03.yml")
    return model


def _assert_identical(expected, actual):
    # Even an additional nonblocking diff needs to appear in the C03 artifact.
    _, diffs = is_semantically_equivalent(expected, actual)
    assert not diffs, [(d.section, d.key, d.category.value) for d in diffs]


def test_c03_native_semantic_diff(generated):
    """Apply only the reviewed C1–C3 changes to the independent native export."""
    evidence = yaml.safe_load((CASE / "semantic_diff.yml").read_text(encoding="utf-8"))
    assert evidence["source"] == "spec.yml"
    assert CASE / evidence["reference"] == REFERENCE
    expected, _ = orcaflex_load(REFERENCE)
    assert len(expected) == 13
    for key in evidence["C1"]:
        assert key.startswith("DefaultView") and key in _SKIP_GENERAL_KEYS
        del expected["General"][key]

    for *parents, key in evidence["C2"]:
        node = expected
        for parent in parents:
            node = node[parent]
        value = node[key]
        assert type(value) is int and float(value) == value
        node[key] = float(value)

    assert evidence["C3"] == ["Environment.VerticalWindVariationFactor"]
    env = expected["Environment"]
    assert env["WindType"] == "Constant"
    assert env["VerticalWindVariationFactor"] is None
    del env["VerticalWindVariationFactor"]
    assert evidence["C4"] == evidence["C5"] == evidence["C6"] == []
    _assert_identical(expected, generated)


def test_c03_library_includes_match_fresh_generation(generated):
    stored = ModularToSingleConverter().merge_to_dict(CASE / "modular/master.yml")
    _assert_identical(stored, generated)


def test_c03_modular_semantic_report(output_dir, monkeypatch):
    """The CLI must retain C3 and flag reference, solver and load changes."""
    monkeypatch.syspath_prepend(str(ROOT / "scripts"))
    import semantic_validate as report

    original = report.load_monolithic(REFERENCE)
    modular = report.load_modular(output_dir)
    sections = report.validate(original, modular)
    assert not [s.name for s in sections if s.has_significant_diffs]
    assert report.summarize(sections)["significant_diffs"] == 0
    env = next(s for s in sections if s.name == "Environment")
    assert [(d.key, d.significance) for d in env.missing_in_mod] == [
        ("VerticalWindVariationFactor", "intentional_omission"),
    ]
    assert original["General"]["RestartStateRecordingTest"] == ""

    # Negative controls. The omitted wind factor is active under API spectrum.
    modular["General"]["RestartStateRecordingTest"] = None
    modular["6DBuoys"][0]["Connection"] = "Unknown constraint"
    leg = next(line for line in modular["Lines"] if line["Name"] == "Leg1")
    leg[SECTIONS][0][1] += 1
    for model in (original, modular):
        model["Environment"]["WindType"] = "API spectrum"
    changed = report.validate(original, modular)
    assert {s.name for s in changed if s.has_significant_diffs} == {
        "General", "Environment", "6DBuoys", "Lines",
    }


def test_c03_analysis_inputs(generated):
    """Pin the load case independently of the diff and the stored includes."""
    general = generated["General"]
    assert general["UnitsSystem"] == "SI"
    assert general["StageDuration"] == [13, 500]
    assert general["ImplicitConstantTimeStep"] == 0.1
    env = generated["Environment"]
    assert env["SeabedOriginDepth"] == 80
    assert env["RefCurrentSpeed"] == 2
    assert env["RefCurrentDirection"] == 125
    (wave,) = env["WaveTrains"]
    assert wave["WaveType"] == "Dean stream"
    assert wave["WaveStreamFunctionOrder"] == 10
    assert (wave["WaveHeight"], wave["WavePeriod"], wave["WaveDirection"]) == (
        5, 13, 120,
    )
    assert generated["Vessels"][0]["PrimaryMotion"] == "Calculated (6 DOF)"
    assert generated["Vessels"][0]["Length"] is None
    assert generated["VesselTypes"][0]["Length"] == 103
    assert generated["Constraints"][0]["DOFFree, DOFInitialValue"] == [
        [False], [False], [False], [False], [False], [True, 0],
    ]


def test_c03_turret_and_mooring_references(generated):
    """Check the actual targets, including both native line section formats."""
    (vessel_type,) = generated["VesselTypes"]
    (vessel,) = generated["Vessels"]
    (rotation,) = generated["Constraints"]
    (buoy,) = generated["6DBuoys"]
    assert vessel["VesselType"] == vessel_type["Name"]
    assert vessel["Draught"] in {d["Name"] for d in vessel_type["Draughts"]}
    assert vessel["Connection"] == "Free"
    assert rotation["InFrameConnection"] == vessel["Name"] == "Vessel"
    assert buoy["Connection"] == rotation["Name"] == "Turret rotation"
    assert buoy["Name"] == "Turret buoy"
    for shape in generated["Shapes"]:
        assert shape["Connection"] == buoy["Name"]

    types = {t["Name"] for t in generated["LineTypes"]}
    clumps = {c["Name"] for c in generated["ClumpTypes"]}
    lines = {line["Name"]: line for line in generated["Lines"]}
    assert len(lines) == 13
    for name, line in lines.items():
        ends = [row[0] for row in line[CONNECTIONS]]
        if "Sections" in line:
            assert ends == [vessel["Name"], vessel["Name"]], name
            refs = [s["LineType"] for s in line["Sections"]]
        else:
            assert ends == [buoy["Name"], "Anchored"], name
            refs = [row[0] for row in line[SECTIONS]]
        assert refs and set(refs) <= types, (name, refs)
        for attachment in line.get(ATTACHMENTS, []):
            assert attachment[0] in clumps, name

    for leg in ("Leg1", "Leg2", "Leg3"):
        assert lines[leg][SECTIONS] == [
            ['13" Wire', 80, 5], ['12" Chain', 100, 5],
            ['13" Wire', 100, 5], ['13" Wire', 480, 5],
        ]
    (friction,) = generated["FrictionCoefficients"].values()
    for line_type, shape, *_ in friction:
        assert line_type in types
        assert shape in {s["Name"] for s in generated["Shapes"]}
