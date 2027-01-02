"""Parameterised OrcaFlex model YAML round trip (issue #2078, first slice).

Licence-free: text models only, no OrcFxAPI.
"""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.solvers.orcaflex.parameterised_model import (
    SPEC_SCHEMA,
    ModelText,
    ModelTextError,
    SpecApplicationError,
    apply_spec,
    dump_model,
    extract,
    load_model,
    main,
    parse_model_text,
    perturb,
    render,
    verify_round_trip,
)

REPO = Path(__file__).resolve().parents[3]

MODEL = """\
%YAML 1.1
# Type: Model
# Program: OrcaFlex 11.6b
---
General:
  StageDuration: [10, 100]
Environment:
  WaterSurfaceZ: 0
  Density: 1.025
  SeabedType: Flat
  WaterDepth: 150
  SeabedNormalStiffness: 100
  SeabedShearStiffness: ~
  SeaSurfaceClarity: 0.5
  WaveTrains:
    - Name: Wave1
      WaveType: JONSWAP
      WaveDirection: 180
      WaveHs: 4.5
      WaveTz: 8
      WaveGamma: 3.3
      WaveSpectrumMinRelFrequency: 0.5
  RefCurrentSpeed: 1
  RefCurrentDirection: 90
  CurrentDepth, CurrentFactor, CurrentRotation:
    - [0, 1, 0]
    - [150, 0.5, 0]
  WindSpeed: 10
LineTypes:
  - Name: Pipe
    Category: General
    OD: 0.3
    ID: 0.25
    MassPerUnitLength: 0.12
    EI: [12000, ~]
    EA: 4.0e6
    CompressionIsLimited: No
    Pen: [1, Solid, Red]
Vessels:
  - Name: Host
    VesselType: Vessel type1
    Draught: Draught1
    Connection: Free
    InitialPosition: [0, 0, 0]
    Orientation: [0, 0, 180]
    PrimaryMotion: None
    IncludeWindLoad: On
Lines:
  - Name: Riser
    IncludeTorsion: No
    TopEnd: End A
    Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, ConnectionzRelativeTo:
      - [Host, 50, 0, -10, 0, 160, 0]
      - [Anchored, 600, 0, 0, 0, 90, 0, ~, Seabed]
    LineType, Length, TargetSegmentLength:
      - [Pipe, 300, 5]
      - [Pipe, 100, 2]
    ContentsDensity: 0.8
    StaticsStep1: Catenary
Shapes:
  - Name: Seabed marker
    Shape: Block
"""


@pytest.fixture
def model():
    return parse_model_text(MODEL)


def test_extract_names_in_scope_parameters(model):
    spec = extract(model).spec
    assert spec["schema"] == SPEC_SCHEMA
    assert spec["source"]["program_version"] == "11.6b"
    env = spec["environment"]
    assert env["water_depth"] == 150
    assert env["seabed_shear_stiffness"] is None
    assert env["wave_trains"]["Wave1"] == {
        "wave_type": "JONSWAP", "direction": 180, "hs": 4.5, "tz": 8, "gamma": 3.3,
        "spectrum_min_rel_frequency": 0.5,
    }
    assert env["current_profile"] == [
        {"depth": 0, "factor": 1, "rotation": 0},
        {"depth": 150, "factor": 0.5, "rotation": 0},
    ]
    assert spec["line_types"]["Pipe"]["bending_stiffness"] == [12000, None]
    assert spec["vessels"]["Host"]["orientation"] == [0, 0, 180]
    line = spec["lines"]["Riser"]
    assert line["sections"][1] == {"line_type": "Pipe", "length": 100, "target_segment_length": 2}
    # A row shorter than its header omits the trailing cells; they stay absent.
    assert "release_stage" not in line["end_connections"][0]
    assert line["end_connections"][1]["z_relative_to"] == "Seabed"


def test_yes_no_on_stay_as_text(model):
    assert extract(model).spec["line_types"]["Pipe"]["compression_is_limited"] == "No"
    text = render(model, extract(model).spec)
    assert "IncludeWindLoad: On" in text
    assert "CompressionIsLimited: No" in text


def test_residual_is_named_per_type(model):
    ext = extract(model)
    env = ext.coverage["Environment"]
    assert env.residual == {"SeaSurfaceClarity": 1}
    assert ext.coverage["Environment.WaveTrains"].residual == {}
    assert ext.coverage["LineTypes"].residual == {"Pen": 1}
    assert ext.coverage["Vessels"].residual == {"IncludeWindLoad": 1}
    assert ext.coverage["Lines"].keys_in_spec == ext.coverage["Lines"].keys
    assert ext.out_of_scope_sections == {"General": 1, "Shapes": 1}
    assert ext.self_contained


def test_both_round_trip_directions(model):
    result = verify_round_trip(model)
    assert result.model_to_model
    assert result.text_model_to_model
    assert result.spec_to_spec
    assert result.residual_preserved


def test_edited_spec_reaches_model_text(model):
    spec = extract(model).spec
    spec["environment"]["water_depth"] = 1200
    spec["lines"]["Riser"]["sections"][0]["length"] = 1350.5
    spec["line_types"]["Pipe"]["outer_diameter"] = 0.3239
    new = parse_model_text(render(model, spec))
    assert new.data["Environment"]["WaterDepth"] == 1200
    assert new.data["Lines"][0]["LineType, Length, TargetSegmentLength"][0] == ["Pipe", 1350.5, 5]
    assert new.data["LineTypes"][0]["OD"] == 0.3239
    # Unchanged residual and key order.
    assert new.data["Shapes"] == model.data["Shapes"]
    assert list(new.data["Environment"]) == list(model.data["Environment"])


def test_perturb_changes_every_number(model):
    spec = extract(model).spec
    edited = perturb(spec)
    assert edited["environment"]["water_depth"] != spec["environment"]["water_depth"]
    assert edited["lines"]["Riser"]["sections"][0]["length"] != 300


def test_sections_can_be_resized_when_every_column_is_in_scope(model):
    spec = extract(model).spec
    spec["lines"]["Riser"]["sections"].append(
        {"line_type": "Pipe", "length": 50, "target_segment_length": 1}
    )
    data = apply_spec(model, spec)
    assert data["Lines"][0]["LineType, Length, TargetSegmentLength"][-1] == ["Pipe", 50, 1]


@pytest.mark.parametrize("edit", ["~: 0.314", "~: 0.314\nunknown: 1"])
def test_null_section_key_refused_with_residual_columns(edit):
    model = load_model(REPO / "docs/domains/orcaflex/examples/raw/D04/D04 J-tube pull in.yml")
    spec = extract(model).spec
    row = spec["lines"]["J Tube"]["sections"][0]
    row.update(yaml.safe_load(edit))
    with pytest.raises(SpecApplicationError, match="None.*not in base table"):
        render(model, spec)


def test_resize_refused_when_table_has_residual_columns():
    text = MODEL.replace(
        "LineType, Length, TargetSegmentLength:\n      - [Pipe, 300, 5]\n      - [Pipe, 100, 2]",
        "LineType, Length, TargetSegmentLength, DisturbanceVessel:\n"
        "      - [Pipe, 300, 5, (none)]\n      - [Pipe, 100, 2, Host]",
    )
    model = parse_model_text(text)
    ext = extract(model)
    assert ext.coverage["Lines"].residual == {
        "LineType, Length, TargetSegmentLength, DisturbanceVessel :: DisturbanceVessel": 1
    }
    assert verify_round_trip(model).ok
    spec = ext.spec
    spec["lines"]["Riser"]["sections"].pop()
    with pytest.raises(SpecApplicationError, match="residual"):
        apply_spec(model, spec)


@pytest.mark.parametrize(
    ("edit", "message"),
    [
        (lambda s: s["lines"].update({"Missing": {}}), "not in the base model"),
        (lambda s: s["vessels"]["Host"].update({"length": 100}), "not present in the base"),
        (lambda s: s["vessels"]["Host"].update({"colour": "red"}), "not a parameter in scope"),
        (lambda s: s.update({"shapes": {}}), "not in scope"),
        (lambda s: s.update({"schema": "other"}), "schema"),
    ],
)
def test_spec_outside_the_base_is_refused(model, edit, message):
    spec = extract(model).spec
    edit(spec)
    with pytest.raises(SpecApplicationError, match=message):
        apply_spec(model, spec)


@pytest.mark.parametrize(
    ("text", "message"),
    [
        ("Environment:\n  WaterDepth: 100\n  WaterDepth: 200\n", "duplicate key 'WaterDepth' at line 3"),
        ("Environment: {}\n---\nLines: []\n", "2 YAML documents"),
        ("Lines:\n  - Name: A\n  - Name: A\n", "duplicate object name"),
        ("Lines:\n  - IncludeTorsion: No\n", "has no Name"),
        ("- 1\n", "not a mapping"),
    ],
)
def test_lossy_text_is_refused(text, message):
    with pytest.raises(ModelTextError, match=message):
        extract(parse_model_text(text))


def test_name_keyed_form_and_object_operations():
    text = (
        "Environment:\n  WaveTrains:\n    Deleted: Wave1\n    New: Wave1\n"
        "    Wave1:\n      WaveType: Airy\n      WaveHeight: 2\n"
        "LineTypes:\n  New:\n    - A\n  A:\n    OD: 0.2\n  B:\n"
        "Lines:\n  New: L\n  L:\n    LineType, Length:\n      - [A, 10]\n"  # identifier-gate: example
    )
    model = parse_model_text(text)
    ext = extract(model)
    assert ext.spec["line_types"] == {"A": {"outer_diameter": 0.2}, "B": {}}
    assert ext.spec["environment"]["wave_trains"]["Wave1"] == {"wave_type": "Airy", "height": 2}
    assert ext.coverage["Environment.WaveTrains"].residual == {
        "<operation New>": 1, "<operation Deleted>": 1,
    }
    assert verify_round_trip(model).ok


def test_dependencies_mark_spec_as_partial():
    text = "BaseFile: base.yml\nLineTypes:\n  - Name: A\n    IncludeFile: a.yml\n"
    ext = extract(parse_model_text(text))
    assert not ext.self_contained
    assert ext.dependencies == {"BaseFile": "base.yml", "LineTypes[0].IncludeFile": "a.yml"}
    assert any("unresolved" in finding for finding in ext.findings)


def test_dumped_text_reparses_to_same_data(model):
    text = dump_model(model.data, model.header)
    assert text.startswith("%YAML 1.1\n# Type: Model")
    assert parse_model_text(text).data == model.data


# Regression cases from the repository's example models (one per family).
CORPUS = [
    "docs/benchmarks/catenary_closed_form/inputs/catenary_c2_elastic.yml",
    "docs/domains/orcaflex/templates/risers/scr_hybrid/base/scr_base.yml",
    "docs/domains/orcaflex/templates/platforms/fpso_hybrid/variations/deep_water_1500m.yml",
    "docs/domains/orcaflex/installation/pipeline/route_a/monolithic/_05_150mLB_umb_a.yml",
    "docs/domains/orcaflex/jumper/sut_mm/resonance/monolithic/SUT_DZ_00deg_1990m_properties.yml",
    "docs/domains/orcaflex/installation/manifold/region_a/monolithic/dz_ahc_on.yml",
    "docs/domains/orcaflex/risers/drilling/gom_semi/gom_semi.yml",
]


@pytest.mark.parametrize("relative", CORPUS)
def test_repository_models_round_trip(relative):
    model = load_model(REPO / relative)
    result = verify_round_trip(model)
    assert result.ok, (
        result.model_to_model, result.text_model_to_model,
        result.spec_to_spec, result.residual_preserved,
    )
    assert any(c.keys_in_spec for c in result.extraction.coverage.values())


def test_report_cli(tmp_path):
    root = tmp_path / "root"
    root.mkdir()
    (root / "a.yml").write_text(MODEL, encoding="utf-8")
    (root / "dup.yml").write_text("Environment:\n  A: 1\n  A: 2\nLines: []\n", encoding="utf-8")
    (root / "fragment.yml").write_text("LineTypes: []\n", encoding="utf-8")
    out = tmp_path / "out"
    assert main([str(root), "--output", str(out)]) == 0
    rows = [json.loads(line) for line in (out / "roundtrip.jsonl").read_text().splitlines()]
    assert [(r["path"], r["status"]) for r in rows] == [("a.yml", "ok"), ("dup.yml", "refused")]
    summary = json.loads((out / "summary.json").read_text())
    assert summary["status"] == {"ok": 1, "refused": 1}
    assert summary["coverage_by_type"]["LineTypes"]["residual"] == {"Pen": 1}


@pytest.mark.parametrize(
    ("text", "message"),
    [
        (
            "Lines:\n  - Name: L\n    LineType, Length:\n      - [A, 1]\n"
            "    LineType, Length, TargetSegmentLength:\n      - [A, 1, 1]\n",
            "more than one source for parameter 'sections'",
        ),
        (
            "Lines:\n  - Name: L\n    Connection, ConnectionX, ConnectionY, ConnectionZ, "
            "ConnectionAzimuth, ConnectionAzm:\n      - [Fixed, 0, 0, 0, 1, 2]\n",
            "more than one source for parameter 'azimuth'",
        ),
        ("Lines:\n  - Name: L\n    LineType, Length:\n      - [A, 1, 2]\n", "longer than its header"),
    ],
)
def test_ambiguous_tables_are_refused(text, message):
    with pytest.raises(ModelTextError, match=message):
        extract(parse_model_text(text))


BUOY_MODEL = """\
Environment:
  WaterDepth: 100
6DBuoys:
  - Name: Float
    BuoyType: Lumped buoy
    Connection: Fixed
    DegreesOfFreedomInStatics: All
    InitialPosition: [0, 0, -20]
    InitialAttitude: [0, 0, 0]
    Mass: 5.5
    MomentsOfInertia: [10, 10, 12]
    CentreOfMass: [0, 0, 0.5]
    Volume: 8
    Height: 2
    DragArea: [3, 3, 4]
    AddedMassCoefficient: [1, 1, 1]
    Pen: [1, Solid, Yellow]
    VertexX, VertexY, VertexZ:
      - [0, 0, 0]
      - [1, 0, 0]
Lines:
  - Name: L
    LineType, Length:
      - [A, 10]
"""


def test_6d_buoys_are_in_the_spec():
    model = parse_model_text(BUOY_MODEL)
    ext = extract(model)
    buoy = ext.spec["buoys_6d"]["Float"]
    assert buoy["buoy_type"] == "Lumped buoy"
    assert buoy["mass"] == 5.5
    assert buoy["moments_of_inertia"] == [10, 10, 12]
    assert buoy["volume"] == 8
    assert buoy["drag_area"] == [3, 3, 4]
    assert buoy["added_mass_coefficient"] == [1, 1, 1]
    cov = ext.coverage["6DBuoys"]
    assert (cov.objects, cov.keys, cov.keys_in_spec) == (1, 14, 12)
    assert cov.residual == {"Pen": 1, "VertexX, VertexY, VertexZ": 1}
    assert "6DBuoys" not in ext.out_of_scope_sections
    assert verify_round_trip(model).ok


def test_edited_6d_buoy_reaches_model_text():
    model = parse_model_text(BUOY_MODEL)
    spec = extract(model).spec
    spec["buoys_6d"]["Float"]["mass"] = 7.25
    spec["buoys_6d"]["Float"]["initial_position"] = [5, 0, -30]
    new = parse_model_text(render(model, spec))
    buoy = new.data["6DBuoys"][0]
    assert (buoy["Mass"], buoy["InitialPosition"]) == (7.25, [5, 0, -30])
    assert list(buoy) == list(model.data["6DBuoys"][0])
    # A key absent from the base is refused, not inserted.
    spec["buoys_6d"]["Float"]["munk_moment_coefficient"] = 1
    with pytest.raises(SpecApplicationError, match="not present in the base"):
        apply_spec(model, spec)


def test_name_keyed_6d_buoys_round_trip():
    text = "6DBuoys:\n  New: B\n  B:\n    Mass: 2\n    Volume: 3\n  C:\n"
    model = parse_model_text(text)
    ext = extract(model)
    assert ext.spec["buoys_6d"] == {"B": {"mass": 2, "volume": 3}, "C": {}}
    assert ext.coverage["6DBuoys"].residual == {"<operation New>": 1}
    assert verify_round_trip(model).ok


def test_repository_6d_buoys_round_trip():
    model = load_model(REPO / "docs/domains/orcaflex/reference/monolithic/v_NF_SZ_PLET_MM.yml")
    result = verify_round_trip(model)
    assert result.ok
    buoys = result.extraction.spec["buoys_6d"]
    assert len(buoys) == result.extraction.coverage["6DBuoys"].objects
    assert sum("mass" in buoy for buoy in buoys.values()) > 0


@pytest.mark.parametrize(
    "text, message",
    [
        ("6DBuoys: 5\n", "neither a list nor a name-keyed mapping"),
        ("6DBuoys:\n  - Mass: 1\n", "has no Name"),
        ("6DBuoys:\n  - Name: B\n  - Name: B\n", "duplicate object name"),
    ],
)
def test_malformed_6d_buoys_are_refused(text, message):
    with pytest.raises(ModelTextError, match=message):
        extract(parse_model_text(text))


@pytest.mark.parametrize("section", ["6DBuoys", "LineTypes", "Vessels", "Lines"])
@pytest.mark.parametrize("value", ["", " ~", " []", " {}", " ''"])
def test_blank_named_section_is_an_empty_section(tmp_path, section, value):
    # Point 1 of the second read: a blank or ~ section was refused by apply_spec.
    sections = dict.fromkeys(["6DBuoys", "LineTypes", "Vessels", "Lines"], " []")
    sections[section] = value
    text = "Environment:\n  WaterDepth: 100\n" + "".join(
        f"{name}:{body}\n" for name, body in sections.items()
    )
    model = parse_model_text(text)
    ext = extract(model)
    assert apply_spec(model, ext.spec) == model.data
    assert verify_round_trip(model).ok
    path = tmp_path / "blank.yml"
    path.write_text(text, encoding="utf-8")
    from digitalmodel.solvers.orcaflex.parameterised_model import corpus_report

    _, summary = corpus_report(tmp_path, [path])
    assert summary["status"] == {"ok": 1}


@pytest.mark.parametrize("text", ["6DBuoys: 0\n", "6DBuoys: false\n", "6DBuoys: text\n"])
def test_falsy_or_scalar_named_section_is_refused_by_extract(text):
    with pytest.raises(ModelTextError, match="neither a list nor a name-keyed mapping"):
        extract(parse_model_text(text))


BUOY_3D_MODEL = """\
Environment:
  WaterDepth: 100
3DBuoys:
  - Name: Mid
    Connection: L
    InitialPosition: [0, 0, 2450]
    ConnectionzRelativeTo: End A
    Mass: 0.5
    Volume: 0
    BulkModulus: Infinity
    Height: 1
    SeabedFrictionCoefficient: 0
    ContactArea: ~
    DisturbanceVessel: (none)
    WaveCalculationMethod: Specified by environment
    DragArea: [0, 0, 0]
    Cd: [1.2, 1.2, 0.8]
    Ca: [1, 1, 0.5]
    IncludedInStatics: Yes
    Pen: [1, Solid, Yellow]
Lines:
  - Name: L
    LineType, Length:
      - [A, 10]
"""


def test_3d_buoys_are_in_the_spec():
    model = parse_model_text(BUOY_3D_MODEL)
    ext = extract(model)
    buoy = ext.spec["buoys_3d"]["Mid"]
    assert buoy["mass"] == 0.5
    assert buoy["initial_position"] == [0, 0, 2450]
    assert buoy["z_relative_to"] == "End A"
    assert buoy["contact_area"] is None
    assert buoy["drag_coefficient"] == [1.2, 1.2, 0.8]
    assert buoy["added_mass_coefficient"] == [1, 1, 0.5]
    assert buoy["included_in_statics"] == "Yes"
    cov = ext.coverage["3DBuoys"]
    assert (cov.objects, cov.keys, cov.keys_in_spec) == (1, 16, 15)
    assert cov.residual == {"Pen": 1}
    assert "3DBuoys" not in ext.out_of_scope_sections
    assert verify_round_trip(model).ok


def test_edited_3d_buoy_reaches_model_text():
    model = parse_model_text(BUOY_3D_MODEL)
    spec = extract(model).spec
    spec["buoys_3d"]["Mid"]["mass"] = 0.75
    spec["buoys_3d"]["Mid"]["drag_coefficient"] = [1, 1, 1]
    new = parse_model_text(render(model, spec))
    buoy = new.data["3DBuoys"][0]
    assert (buoy["Mass"], buoy["Cd"]) == (0.75, [1, 1, 1])
    assert list(buoy) == list(model.data["3DBuoys"][0])
    spec["buoys_3d"]["Mid"]["diameter"] = 2
    with pytest.raises(SpecApplicationError, match="not present in the base"):
        apply_spec(model, spec)


def test_legacy_3d_buoy_keys_share_spec_names():
    # Hand-written templates spell drag and added mass the older way.
    text = (
        "3DBuoys:\n  - Name: C\n    BuoyType: Towed fish\n    InitialX: 30\n"
        "    DragAreaZ: 50.3\n    DragCoefficient: 0.8\n    AddedMassCoefficient: 0.5\n"
    )
    model = parse_model_text(text)
    buoy = extract(model).spec["buoys_3d"]["C"]
    assert buoy == {
        "buoy_type": "Towed fish", "initial_x": 30, "drag_area_z": 50.3,
        "drag_coefficient": 0.8, "added_mass_coefficient": 0.5,
    }
    assert verify_round_trip(model).ok
    both = text + "    Cd: [1, 1, 1]\n"
    with pytest.raises(ModelTextError, match="more than one source for parameter 'drag_coefficient'"):
        extract(parse_model_text(both))


def test_repository_3d_buoys_round_trip():
    path = REPO / "docs/domains/orcaflex/pipeline/installation/floating/30in_pipeline/monolithic.yml"
    result = verify_round_trip(load_model(path))
    assert result.ok
    buoys = result.extraction.spec["buoys_3d"]
    assert buoys["Mid-pipe"]["initial_position"] == [0, 0, 2450]
    assert result.extraction.coverage["3DBuoys"].objects == len(buoys)


@pytest.mark.parametrize(
    "text, message",
    [
        ("3DBuoys: 0\n", "neither a list nor a name-keyed mapping"),
        ("3DBuoys: false\n", "neither a list nor a name-keyed mapping"),
        ("3DBuoys:\n  - Mass: 1\n", "has no Name"),
        ("3DBuoys:\n  - Name: B\n  - Name: B\n", "duplicate object name"),
        ("3DBuoys:\n  B: 5\n", "is not a mapping"),
    ],
)
def test_malformed_3d_buoys_are_refused(text, message):
    with pytest.raises(ModelTextError, match=message):
        extract(parse_model_text(text))


@pytest.mark.parametrize("value", ["", " ~", " []", " {}", " ''"])
def test_blank_3d_buoy_section_is_empty(value):
    model = parse_model_text(f"3DBuoys:{value}\n")
    ext = extract(model)
    assert ext.spec["buoys_3d"] == {}
    assert apply_spec(model, ext.spec) == model.data
    assert verify_round_trip(model).ok


def test_repository_wing_coefficients_round_trip():
    model = load_model(REPO / "docs/domains/orcaflex/examples/raw/I01/I01 Streamer array.yml")
    result = verify_round_trip(model)
    assert result.ok
    ext = result.extraction
    rows = ext.spec["wing_types"]["Prandtl199"]["coefficients"]
    assert rows[0] == {"angle": -90, "lift": 0, "drag": 1, "moment": 0}
    assert rows[-1]["angle"] == 90
    coverage = ext.coverage["WingTypes"]
    assert (coverage.objects, coverage.keys_in_spec, coverage.keys) == (1, 4, 7)
    assert coverage.residual == {"UAEnabled": 1, "PenMode": 1, "ShadedDrawingCullingMode": 1}
    assert "WingTypes" not in ext.out_of_scope_sections


def test_wing_edits_preserve_column_order_and_residual():
    key = "Drag, Angle, Extra, Moment, Lift"
    model = parse_model_text(f"WingTypes:\n  Foil:\n    {key}: [[0.1, 0, keep, -100e-6, 1]]")
    assert verify_round_trip(model).ok
    ext = extract(model)
    rows = ext.spec["wing_types"]["Foil"]["coefficients"]
    assert rows[0]["moment"] == -0.0001
    rows[0]["lift"] = np.int32(2)
    edited = parse_model_text(render(model, ext.spec))
    assert edited.data["WingTypes"]["Foil"][key] == [[0.1, 0, "keep", "-100e-6", 2]]
    assert ext.coverage["WingTypes"].residual == {f"{key} :: Extra": 1}
    rows.append(rows[0])
    with pytest.raises(SpecApplicationError, match="residual"):
        apply_spec(model, ext.spec)


def test_wing_table_without_moment_stays_residual():
    key = "Angle, Lift, Drag"
    model = parse_model_text(f"WingTypes:\n  Foil:\n    {key}: [[0, 1, 2]]")
    assert extract(model).coverage["WingTypes"].residual == {key: 1}
    assert verify_round_trip(model).ok


@pytest.mark.parametrize("prefix", ["", "[0, 0.1, 0.02, 0], "], ids=["edited", "removed"])
def test_saved_wing_spec_refuses_overlong_base_row(prefix):
    key = "Angle, Lift, Drag, Moment"
    header = f"WingTypes:\n  Foil:\n    {key}: "
    spec = extract(parse_model_text(header + "[[0, 0.1, 0.02, 0]]")).spec
    spec["wing_types"]["Foil"]["coefficients"][0]["lift"] = 0.15

    valid = parse_model_text(header + f"[{prefix}[0, 0.1, 0.02, 0]]")
    assert apply_spec(valid, spec)["WingTypes"]["Foil"][key] == [[0, 0.15, 0.02, 0]]

    overlong = parse_model_text(header + f"[{prefix}[0, 0.1, 0.02, 0, 0.7]]")
    with pytest.raises(SpecApplicationError, match="longer than its header"):
        render(overlong, spec)


@pytest.mark.parametrize("row", ["[0, 1, 2]", "~"])
def test_wing_resize_refuses_malformed_base_row(row):
    header = "WingTypes:\n  Foil:\n    Angle, Lift, Drag, Moment: "
    spec = extract(parse_model_text(header + "[]")).spec
    with pytest.raises(SpecApplicationError, match="coefficients"):
        apply_spec(parse_model_text(header + f"[{row}]"), spec)


INVALID_WING_CELLS = [
    True, np.bool_(False), np.ma.masked, np.nan, np.inf, None, 1j,
    np.timedelta64(1), np.datetime64("NaT"), "bad", "1e999",
]


@pytest.mark.parametrize("bad", INVALID_WING_CELLS)
def test_saved_wing_spec_refuses_invalid_base_cells(bad):
    key = "Angle, Lift, Drag, Moment"
    model = parse_model_text(f"WingTypes:\n  Foil:\n    {key}: [[0, 1, 2, 3]]")
    spec = extract(model).spec
    row = model.data["WingTypes"]["Foil"][key][0]
    for index, column in enumerate(key.split(", ")):
        original = row[index]
        row[index] = bad
        with pytest.raises(SpecApplicationError, match=column):
            apply_spec(model, spec)
        row[index] = original


@pytest.mark.parametrize("row", ["[0, 1, 2]", "[.nan, 1, 2, 3]", "[0, 1, ~, 3]", "[0, 1, 2, bad]"])
def test_invalid_wing_source_row_is_refused(row):
    with pytest.raises(ModelTextError, match="WingTypes"):
        extract(parse_model_text(f"WingTypes:\n  Foil:\n    Angle, Lift, Drag, Moment: [{row}]"))


@pytest.mark.parametrize("bad", INVALID_WING_CELLS)
def test_invalid_wing_edits_are_refused(bad):
    model = parse_model_text("WingTypes:\n  Foil:\n    Angle, Lift, Drag, Moment: [[0, 1, 2, 3]]")
    spec = extract(model).spec
    row = spec["wing_types"]["Foil"]["coefficients"][0]
    for column in row:
        original = row[column]
        row[column] = bad
        with pytest.raises(SpecApplicationError, match=column):
            apply_spec(model, spec)
        row[column] = original


@pytest.mark.parametrize("table", ["0", "{}", "~", "false"])
def test_invalid_wing_table_is_refused(table):
    with pytest.raises(ModelTextError, match="WingTypes"):
        extract(parse_model_text(f"WingTypes:\n  Foil:\n    Angle, Lift, Drag, Moment: {table}"))


def test_repository_morison_diameters_round_trip():
    model = load_model(REPO / "docs/domains/orcaflex/examples/raw/L02/L02 OC4 Semi-sub.yml")
    result = verify_round_trip(model)
    assert result.ok
    ext = result.extraction
    types = ext.spec["morison_element_types"]
    assert [p["normal_drag_diameter"] for p in types.values()] == [12, 24, 6.5, 1.6]
    assert types["Pontoon morison"]["normal_hydrodynamic_diameter"] == 1.6
    cov = ext.coverage["MorisonElementTypes"]
    assert (cov.objects, cov.keys_in_spec, cov.keys) == (4, 8, 32)
    assert cov.residual == dict.fromkeys(
        ["AxialDragDiameter", "AxialHydrodynamicDiameter", "Ca", "Cd", "Cm", "Pen"], 4
    )
    types["UC morison"]["normal_drag_diameter"] = np.int32(0)
    types["Pontoon morison"]["normal_hydrodynamic_diameter"] = 3 * 0.1
    edited = parse_model_text(render(model, ext.spec)).data["MorisonElementTypes"]
    first, *middle, last = model.data["MorisonElementTypes"]
    assert edited == [
        {**first, "NormalDragDiameter": 0}, *middle,
        {**last, "NormalHydrodynamicDiameter": 3 * 0.1},
    ]


@pytest.mark.parametrize("key", ["NormalDragDiameter", "NormalHydrodynamicDiameter"])
@pytest.mark.parametrize("partial", [False, True], ids=["full", "port-only"])
def test_morison_edit_is_independent_with_shared_properties(key, partial):
    props = {key: 1.6, "AxialDragDiameter": 0}
    base = {"MorisonElementTypes": dict.fromkeys(["Port", "Starboard"], props)}
    model = ModelText(base, [])
    spec = extract(model).spec
    types = spec["morison_element_types"]
    if partial:
        del types["Starboard"]
    diameter, = types["Port"]
    types["Port"][diameter] = 2.4

    edited = apply_spec(base, spec)["MorisonElementTypes"]
    assert edited["Port"] == {key: 2.4, "AxialDragDiameter": 0}
    assert edited["Starboard"] == {key: 1.6, "AxialDragDiameter": 0}
    assert props[key] == 1.6


@pytest.mark.parametrize("key", ["NormalDragDiameter", "NormalHydrodynamicDiameter"])
def test_morison_single_diameter(key):
    model = parse_model_text(f"MorisonElementTypes:\n  Tube:\n    {key}: 1e-3")
    spec = extract(model).spec
    params = spec["morison_element_types"]["Tube"]
    assert list(params.values()) == [0.001]
    assert verify_round_trip(model).ok
    params[next(iter(params))] = np.int32(0)
    assert parse_model_text(render(model, spec)).data["MorisonElementTypes"]["Tube"] == {key: 0}


@pytest.mark.parametrize("key", ["NormalDragDiameter", "NormalHydrodynamicDiameter"])
@pytest.mark.parametrize("bad", [*INVALID_WING_CELLS, -0.1])
def test_invalid_morison_diameter(key, bad):
    model = parse_model_text(f"MorisonElementTypes:\n  Tube:\n    {key}: 0")
    spec = extract(model).spec
    model.data["MorisonElementTypes"]["Tube"][key] = bad
    with pytest.raises(ModelTextError, match=key):
        extract(model)
    with pytest.raises(SpecApplicationError, match=key):
        apply_spec(model, spec)
    model.data["MorisonElementTypes"]["Tube"][key] = 0
    params = spec["morison_element_types"]["Tube"]
    params[next(iter(params))] = bad
    with pytest.raises(SpecApplicationError, match="diameter"):
        apply_spec(model, spec)


def test_morison_numpy_integer_base_matches_yaml_fingerprint():
    model = parse_model_text("MorisonElementTypes:\n  Tube:\n    NormalDragDiameter: 0")
    expected = extract(model).spec
    model.data["MorisonElementTypes"]["Tube"]["NormalDragDiameter"] = np.int32(0)
    assert extract(model).spec == expected
    assert verify_round_trip(model).ok


EXPANSION_HEADER = "ExpansionTableTemperature, ExpansionTablePressure, ExpansionTableExpansionFactor"


@pytest.mark.parametrize("case", ["walking", "lateral buckling"])
def test_repository_expansion_factors_round_trip(case):
    model = load_model(REPO / f"docs/domains/orcaflex/examples/raw/M01/M01 Pipeline {case}.yml")
    result = verify_round_trip(model)
    assert result.ok
    ext = result.extraction
    rows = ext.spec["expansion_tables"]["Expansion table steel"]["factors"]
    assert rows == [
        {"temperature": t, "pressure": "N/A", "factor": f}
        for t, f in [(0, 1), (100, 1.00106), (200, 1.00212)]
    ]
    cov = ext.coverage["ExpansionTables"]
    assert (cov.objects, cov.keys_in_spec, cov.keys) == (1, 1, 3)
    assert cov.residual == {
        f"{EXPANSION_HEADER} :: ExpansionTable{axis}": 1 for axis in ("Temperature", "Pressure")
    }
    for row, value in zip(rows, [1 - 0.1, 1 + 3 * 0.1, np.int32(2)], strict=True):
        row["factor"] = value
    edited = parse_model_text(render(model, ext.spec)).data["ExpansionTables"]
    assert edited[0][EXPANSION_HEADER] == [[0, "N/A", 0.9], [100, "N/A", 1.3], [200, "N/A", 2]]
    rows.pop()
    with pytest.raises(SpecApplicationError, match="row count"):
        apply_spec(model, ext.spec)


@pytest.mark.parametrize("bad", [*INVALID_WING_CELLS, "N/A", np.ma.array(1, mask=True)])
def test_invalid_expansion_factor_is_refused(bad):
    model = parse_model_text(f"ExpansionTables:\n  Steel:\n    {EXPANSION_HEADER}: [[0, N/A, 1]]")
    spec = extract(model).spec
    row = model.data["ExpansionTables"]["Steel"][EXPANSION_HEADER][0]
    row[-1] = bad
    with pytest.raises(ModelTextError, match="ExpansionTableExpansionFactor"):
        extract(model)
    with pytest.raises(SpecApplicationError, match="ExpansionTableExpansionFactor"):
        apply_spec(model, spec)
    row[-1] = 1
    spec["expansion_tables"]["Steel"]["factors"][0]["factor"] = bad
    with pytest.raises(SpecApplicationError, match="factor"):
        apply_spec(model, spec)


@pytest.mark.parametrize("missing", EXPANSION_HEADER.split(", "))
def test_incomplete_expansion_header_stays_residual(missing):
    key = ", ".join(c for c in EXPANSION_HEADER.split(", ") if c != missing)
    model = parse_model_text(f"ExpansionTables:\n  Steel:\n    {key}: [[1, 2]]")
    ext = extract(model)
    assert ext.spec["expansion_tables"] == {"Steel": {}}
    assert ext.coverage["ExpansionTables"].residual == {key: 1}
    assert verify_round_trip(model).ok


def test_expansion_factor_first_with_pressure_and_extra_column():
    key = "ExpansionTableExpansionFactor, ExpansionTablePressure, ExpansionTableTemperature, Tag"
    model = parse_model_text(f"ExpansionTables:\n  Steel:\n    {key}: [[1e-3, 5, N/A, keep]]")
    spec = extract(model).spec
    assert apply_spec(model, spec) == model.data
    factors = spec["expansion_tables"]["Steel"]["factors"]
    assert factors == [{"temperature": "N/A", "pressure": 5, "factor": 0.001}]
    factors[0]["factor"] = np.int32(2)
    assert apply_spec(model, spec)["ExpansionTables"]["Steel"][key] == [[2, 5, "N/A", "keep"]]
    model.data["ExpansionTables"]["Steel"][key] = [[1, 5]]
    with pytest.raises(ModelTextError, match="incomplete"):
        extract(model)
    with pytest.raises(SpecApplicationError, match="incomplete"):
        apply_spec(model, spec)


@pytest.mark.parametrize("index", [0, 1])
@pytest.mark.parametrize("bad", [*INVALID_WING_CELLS, "N/A"])
def test_invalid_or_partly_missing_expansion_axis_is_refused(index, bad):
    model = parse_model_text(f"ExpansionTables:\n  Steel:\n    {EXPANSION_HEADER}: [[0, 5, 1], [1, 5, 2]]")
    spec = extract(model).spec
    model.data["ExpansionTables"]["Steel"][EXPANSION_HEADER][1][index] = bad
    axis = EXPANSION_HEADER.split(", ")[index]
    with pytest.raises(ModelTextError, match=axis):
        extract(model)
    with pytest.raises(SpecApplicationError, match=axis):
        apply_spec(model, spec)


GRID_ROWS = [[0, 0, 1], [0, 5000, 1.0001], [100, 0, 1.00106], [100, 5000, 1.00116]]


def _grid_model(rows):
    return parse_model_text(f"ExpansionTables:\n  Steel:\n    {EXPANSION_HEADER}: {rows}")


def test_saved_factors_follow_their_grid_point_not_row_order():
    """A saved spec is refused when the base grid rows were reordered (review round 2)."""
    model = _grid_model(GRID_ROWS)
    spec = extract(model).spec
    assert spec["expansion_tables"]["Steel"]["factors"][2] == {"temperature": 100, "pressure": 0, "factor": 1.00106}
    table = model.data["ExpansionTables"]["Steel"]
    table[EXPANSION_HEADER] = [GRID_ROWS[0], GRID_ROWS[2], GRID_ROWS[1], GRID_ROWS[3]]
    with pytest.raises(SpecApplicationError, match="grid changed"):
        apply_spec(model, spec)
    table[EXPANSION_HEADER] = [list(r) for r in GRID_ROWS]
    assert apply_spec(model, spec) == model.data


@pytest.mark.parametrize("axis, value", [
    ("temperature", 1), ("pressure", 1), ("pressure", "N/A"), ("temperature", "0"),
    *[(axis, bad) for axis in ("temperature", "pressure") for bad in INVALID_WING_CELLS],
])
def test_saved_grid_point_must_be_valid_and_match_base(axis, value):
    model = _grid_model(GRID_ROWS)
    spec = extract(model).spec
    spec["expansion_tables"]["Steel"]["factors"][0][axis] = value
    with pytest.raises(SpecApplicationError, match=axis):
        apply_spec(model, spec)


def test_saved_grid_point_accepts_equal_numeric_spellings():
    model = parse_model_text(f"ExpansionTables:\n  Steel:\n    {EXPANSION_HEADER}: [[1e2, N/A, 1]]")
    spec = extract(model).spec
    row = spec["expansion_tables"]["Steel"]["factors"][0]
    assert row == {"temperature": 100.0, "pressure": "N/A", "factor": 1}
    row["temperature"] = np.int32(100)
    assert apply_spec(model, spec) == model.data
    del row["pressure"]
    with pytest.raises(SpecApplicationError, match="expected"):
        apply_spec(model, spec)


SPECTRUM_KEYS = {
    "WaveSpectrumMinRelFrequency": "spectrum_min_rel_frequency",
    "WaveSpectrumMaxRelFrequency": "spectrum_max_rel_frequency",
    "WaveSpectrumMaxComponentFrequencyRange": "spectrum_max_component_frequency_range",
}


def _wave_model(values: str) -> ModelText:
    return parse_model_text(
        "Environment:\n  WaveTrains:\n    - Name: Wave1\n      WaveType: JONSWAP\n" + values
    )


def test_spectrum_discretisation_is_in_the_spec():
    model = _wave_model(
        "      WaveSpectrumMinRelFrequency: 0.5\n      WaveSpectrumMaxRelFrequency: 10\n"
        "      WaveSpectrumMaxComponentFrequencyRange: 5e-2\n"
    )
    ext = extract(model)
    wave = ext.spec["environment"]["wave_trains"]["Wave1"]
    assert wave == {
        "wave_type": "JONSWAP", "spectrum_min_rel_frequency": 0.5,
        "spectrum_max_rel_frequency": 10, "spectrum_max_component_frequency_range": 0.05,
    }
    assert ext.coverage["Environment.WaveTrains"].residual == {}
    assert verify_round_trip(model).ok
    # The unchanged exponent token keeps its spelling; edits are written.
    assert "5e-2" in render(model, ext.spec)
    wave["spectrum_min_rel_frequency"] = 3 * 0.1
    wave["spectrum_max_rel_frequency"] = np.int32(12)
    edited = parse_model_text(render(model, ext.spec)).data["Environment"]["WaveTrains"][0]
    assert edited["WaveSpectrumMinRelFrequency"] == 3 * 0.1
    assert edited["WaveSpectrumMaxRelFrequency"] == 12
    assert type(edited["WaveSpectrumMaxRelFrequency"]) is int


def test_unlimited_component_frequency_range_round_trips():
    model = _wave_model("      WaveSpectrumMaxComponentFrequencyRange: ~\n")
    spec = extract(model).spec
    wave = spec["environment"]["wave_trains"]["Wave1"]
    assert wave["spectrum_max_component_frequency_range"] is None
    assert verify_round_trip(model).ok
    wave["spectrum_max_component_frequency_range"] = 0.05
    assert apply_spec(model, spec)["Environment"]["WaveTrains"][0][
        "WaveSpectrumMaxComponentFrequencyRange"] == 0.05


@pytest.mark.parametrize("key", SPECTRUM_KEYS)
@pytest.mark.parametrize("bad", [*INVALID_WING_CELLS, 0, 0.0, -0.1, "1e-999"])
def test_invalid_spectrum_discretisation_is_refused(key, bad):
    if bad is None and key == "WaveSpectrumMaxComponentFrequencyRange":
        pytest.skip("~ means the component ranges are not limited")
    model = _wave_model(f"      {key}: 0.5\n")
    spec = extract(model).spec
    wave = model.data["Environment"]["WaveTrains"][0]
    wave[key] = bad
    with pytest.raises(ModelTextError, match=key):
        extract(model)
    with pytest.raises(SpecApplicationError, match=key):
        apply_spec(model, spec)
    wave[key] = 0.5
    spec["environment"]["wave_trains"]["Wave1"][SPECTRUM_KEYS[key]] = bad
    with pytest.raises(SpecApplicationError, match=SPECTRUM_KEYS[key]):
        apply_spec(model, spec)


@pytest.mark.parametrize("key", SPECTRUM_KEYS)
def test_smallest_positive_spectrum_value_is_accepted(key):
    model = _wave_model(f"      {key}: 0.5\n")
    spec = extract(model).spec
    # 0.1 + 0.2 - 0.3 is the rounding residue callers get; it is above zero.
    spec["environment"]["wave_trains"]["Wave1"][SPECTRUM_KEYS[key]] = 0.1 + 0.2 - 0.3
    assert apply_spec(model, spec)["Environment"]["WaveTrains"][0][key] == 0.1 + 0.2 - 0.3
