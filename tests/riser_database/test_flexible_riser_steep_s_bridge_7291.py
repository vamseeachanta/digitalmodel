"""A02 steep-S flexible riser rows through the OrcaFlex bridge (#7291).

Comparator: the held public Orcina A02 Steep S model,
docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes/: 07_lines.yml
(the four 10" lines, tethers and bridles), 05_line_types.yml ('2" chain') and
08_buoys.yml (6D lumped buoy 'Arch'), OrcaFlex SI units (m, te, kN). The test
reads the files itself; it does not call extract_row for these values.
"""

from __future__ import annotations

import math
from pathlib import Path

import pytest
import yaml

from digitalmodel.riser_database.flexible_riser_cases import (
    ARCH_BRIDGE_GAPS,
    DATABASE_DIR,
    expand_cases,
    load_flexible_rows,
    to_modular_spec,
)

ROOT = Path(__file__).resolve().parents[2]
MODEL = ROOT / "docs/domains/orcaflex/examples/modular/A02/A02 Steep S/includes"
WAVES = [{"name": "source", "height_m": 7.0, "period_s": 8.0}]
CONNECTION = ("Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionAzimuth, "
              "ConnectionDeclination, ConnectionGamma, ConnectionReleaseStage, "
              "ConnectionzRelativeTo")


def _example(part):
    return yaml.safe_load((MODEL / part).read_text(encoding="utf-8"))


@pytest.fixture(scope="module")
def rows():
    return {row["id"]: row for row in load_flexible_rows(DATABASE_DIR)}


def _spec(row):
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    (case,) = expand_cases([row], waves=WAVES, vessel_offsets_m=[0.0])
    return case, ProjectInputSpec.model_validate(to_modular_spec(case))


def test_chain_drag_diameters_are_held_from_the_example(rows):
    (chain,) = [t for t in _example("05_line_types.yml")["LineTypes"]
                if t["Name"] == '2" chain']
    for row_id in ("orcina-a02-steep-s", "orcina-a02-steep-s-west"):
        line_type = rows[row_id]["arch_moorings"]["line_type"]
        assert line_type["normal_drag_diameter_m"] == chain["NormalDragLiftDiameter"] == 0.05
        assert line_type["axial_drag_diameter_m"] == pytest.approx(
            chain["AxialDragLiftDiameter"], rel=1e-12)


@pytest.mark.parametrize("row_id, upper, lower, tether_names", [
    ("orcina-a02-steep-s", '10" upper East', '10" lower East', ["Tether E", "Tether W"]),
    ("orcina-a02-steep-s-west", '10" upper West', '10" lower West', ["Tether E", "Tether W"]),
])
def test_steep_s_row_builds_buoy_lines_tethers_and_bridles(rows, tmp_path, row_id, upper,
                                                           lower, tether_names):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

    case, spec = _spec(rows[row_id])
    riser = spec.riser
    (buoy,) = riser.buoys
    (held,) = _example("08_buoys.yml")["6DBuoys"]
    assert buoy.name == held["Name"] == "Arch"
    assert buoy.mass == pytest.approx(held["Mass"]) == pytest.approx(99.0)  # te
    assert buoy.volume == held["Volume"] == 147.0
    assert buoy.height == held["Height"]
    assert buoy.position == pytest.approx(held["InitialPosition"], abs=1e-9)
    assert buoy.moments_of_inertia == pytest.approx(held["MomentsOfInertia"])  # te.m2
    assert buoy.centre_of_mass == held["CentreOfMass"]
    assert buoy.centre_of_volume == held["CentreOfVolume"]
    assert buoy.drag_area == held["DragArea"]
    assert buoy.drag_coefficient == held["DragForceCoefficient"]
    assert buoy.added_mass_coefficient == held["AddedMassCoefficient"]

    by_name = {line.name: line for line in riser.lines}
    assert set(by_name) == {upper, lower, *tether_names,
                            "Bridle NE", "Bridle SE", "Bridle NW", "Bridle SW"}
    held_lines = {x["Name"]: x for x in _example("07_lines.yml")["Lines"]}
    for name in (upper, lower, *tether_names, "Bridle NE"):
        sections = held_lines[name]["LineType, Length, TargetSegmentLength"]
        assert [s.length for s in by_name[name].sections] == [float(s[1]) for s in sections]
    assert by_name[upper].end_b.type.value == "buoy" and by_name[upper].end_b.name == "Arch"
    assert by_name[lower].end_a.type.value == "buoy" and by_name[lower].end_a.name == "Arch"
    lower_end_b = held_lines[lower][CONNECTION][1]
    assert by_name[lower].end_b.type.value == "anchor"
    assert by_name[lower].end_b.position == pytest.approx(lower_end_b[1:4])
    # End bending stiffness: held 'Infinity' (fixed) at the upper line's Arch end and
    # at both ends of the lower line, 0 (pinned) at the host end.
    stiff = "ConnectionxBendingStiffness, ConnectionyBendingStiffness"
    assert [held_lines[upper][stiff][i][0] for i in (0, 1)] == [0, "Infinity"]
    assert [held_lines[lower][stiff][i][0] for i in (0, 1)] == ["Infinity", "Infinity"]
    assert by_name[upper].end_a.bending_stiffness == 0
    assert by_name[upper].end_b.bending_stiffness == math.inf
    assert by_name[lower].end_a.bending_stiffness == math.inf
    assert by_name[lower].end_b.bending_stiffness == math.inf
    tether_e = held_lines["Tether E"][CONNECTION]
    assert by_name["Tether E"].end_a.type.value == "free"
    assert by_name["Tether E"].end_a.position == pytest.approx(tether_e[0][1:4])
    assert by_name["Tether E"].end_b.position == pytest.approx(tether_e[1][1:4])
    bridle = by_name["Bridle NE"]
    assert (bridle.end_a.name, bridle.end_b.type.value, bridle.end_b.name) == (
        "Arch", "line", "Tether E")

    types = {t.description: t for t in riser.line_types}
    chain = types['2" chain']
    assert chain.mass_per_length == pytest.approx(0.05475)  # te/m
    assert chain.axial_stiffness == pytest.approx(252.5e3)  # kN
    # Drag per metre is kept on the OD: Cd_OD = Cd * D_drag / OD.
    assert chain.drag_coefficient == pytest.approx(2.6 * 0.05 / 0.0945)
    assert chain.axial_drag_coefficient == pytest.approx(1.4 * 0.015915494309189534 / 0.0945)

    out = tmp_path / case["case_id"]
    ModularModelGenerator.from_spec(spec).generate(out)
    written = {x["Name"]: x for x in yaml.safe_load(
        (out / "includes" / "07_riser_lines.yml").read_text())["Lines"]}
    written_stiff = ("ConnectionxBendingStiffness, ConnectionyBendingStiffness, "
                     "ConnectionTwistingStiffness, ConnectionDamping")
    for name, ends in ((upper, [0, "Infinity"]), (lower, ["Infinity", "Infinity"])):
        assert [row[0] for row in written[name][written_stiff]] == ends
    built = "\n".join(p.read_text() for p in (out / "includes").glob("*.yml"))
    for name in ("Arch", upper, lower, "Tether W", "Bridle SW"):
        assert name in built


def test_written_spec_names_what_it_does_not_carry(rows):
    case, spec = _spec(rows["orcina-a02-steep-s"])
    assert any("drag area moments" in gap for gap in ARCH_BRIDGE_GAPS)
    assert all(gap.startswith(("not carried", "not established")) for gap in ARCH_BRIDGE_GAPS)
    assert spec.metadata.description.endswith("steep_s riser on a mid-water arch")


def test_steep_s_rows_write_no_link(rows):
    # Only the pliant-S lower line has a seabed tether (test_flexible_riser_pliant_s_bridge_7291.py).
    for row_id in ("orcina-a02-steep-s", "orcina-a02-steep-s-west"):
        _, spec = _spec(rows[row_id])
        assert not spec.riser.links


# --- Follow-up to #8405 (after-merge read) -------------------------------------------
# Point 1: the chain's drag diameters are refused unless finite and positive, at
# extraction (_arch_moorings) and in the bridge (to_modular_spec), before Cd is scaled.
# Point 2: the Arch's held InitialAttitude is carried through extraction, catalogue and
# bridge into the written 6D buoy.

import datetime as _dt
import json as _json
import shutil as _shutil

import numpy as np

from digitalmodel.riser_database import flexible_riser_cases as _frc

HELD_ATTITUDE = [2.78721094375088, -1.7634032629383, 10]  # 08_buoys.yml 'Arch', deg
DIAMETER_KEYS = ("NormalDragLiftDiameter", "AxialDragLiftDiameter")
BAD_SCALARS = [
    pytest.param(True, id="bool"),
    pytest.param(np.bool_(True), id="numpy-bool"),
    pytest.param(np.ma.masked, id="masked"),
    pytest.param(float("nan"), id="nan"),
    pytest.param(float("inf"), id="inf"),
    pytest.param(None, id="none"),
    pytest.param(0.0, id="zero"),
    pytest.param(-0.05, id="negative"),
    pytest.param(np.timedelta64(1, "s"), id="numpy-timedelta"),
    pytest.param(_dt.timedelta(seconds=1), id="timedelta"),
    pytest.param(_dt.date(2020, 1, 1), id="date"),
    pytest.param(_dt.datetime(2020, 1, 1), id="datetime"),
    pytest.param(0.05 + 0j, id="complex"),
    pytest.param("abc", id="malformed-text"),
    pytest.param("0.05 m", id="text-with-unit"),
    pytest.param("", id="empty-text"),
]
# The catalogue is JSON: a number written as text is refused there. The YAML
# example is read as YAML 1.2, so '5e-2' text is a number at extraction (as EA).
BRIDGE_BAD_SCALARS = [*BAD_SCALARS, pytest.param("0.05", id="numeric-text")]


def _moorings_inputs():
    lines = _example("07_lines.yml")["Lines"]
    types = _example("05_line_types.yml")["LineTypes"]
    return lines, types


def _chain(types):
    (chain,) = [t for t in types if t["Name"] == '2" chain']
    return chain


@pytest.mark.parametrize("key", DIAMETER_KEYS)
@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_arch_moorings_refuses_a_bad_drag_diameter(key, bad):
    lines, types = _moorings_inputs()
    _chain(types)[key] = bad
    with pytest.raises((TypeError, ValueError)):
        _frc._arch_moorings(lines, types, "Arch")


@pytest.mark.parametrize("key", DIAMETER_KEYS)
def test_arch_moorings_refuses_a_missing_drag_diameter(key):
    lines, types = _moorings_inputs()
    del _chain(types)[key]
    with pytest.raises((TypeError, ValueError)):
        _frc._arch_moorings(lines, types, "Arch")


def test_arch_moorings_accepts_numpy_numbers():
    lines, types = _moorings_inputs()
    chain = _chain(types)
    held = _frc._arch_moorings(lines, types, "Arch")["line_type"]
    chain["NormalDragLiftDiameter"] = np.float64(0.05)
    chain["AxialDragLiftDiameter"] = np.float32(chain["AxialDragLiftDiameter"])
    chain["OD"] = np.float64(chain["OD"])
    got = _frc._arch_moorings(lines, types, "Arch")["line_type"]
    assert got["normal_drag_diameter_m"] == 0.05
    assert got["axial_drag_diameter_m"] == pytest.approx(held["axial_drag_diameter_m"], rel=1e-7)
    chain["NormalDragLiftDiameter"] = np.int64(1)  # a NumPy integer is a real number
    assert _frc._arch_moorings(lines, types, "Arch")["line_type"]["normal_drag_diameter_m"] == 1.0
    chain["NormalDragLiftDiameter"] = "5e-2"  # YAML 1.2 float text, as the held EA
    assert _frc._arch_moorings(lines, types, "Arch")["line_type"]["normal_drag_diameter_m"] == 0.05


def test_extract_row_refuses_a_boolean_chain_diameter(tmp_path):
    # The read's reproduction: NormalDragLiftDiameter: true in a copy of A02 Steep S.
    source = tmp_path / "A02 Steep S"
    _shutil.copytree(MODEL.parent, source)
    path = source / "includes" / "05_line_types.yml"
    text = path.read_text(encoding="utf-8")
    assert text.count("NormalDragLiftDiameter: 0.05\n") == 1
    path.write_text(text.replace("NormalDragLiftDiameter: 0.05\n",
                                 "NormalDragLiftDiameter: true\n"), encoding="utf-8")
    with pytest.raises(TypeError, match="NormalDragLiftDiameter"):
        _frc.extract_row(source, '10" upper East', lower_line_name='10" lower East')


@pytest.mark.parametrize("key", ["normal_drag_diameter_m", "axial_drag_diameter_m"])
@pytest.mark.parametrize("bad", BRIDGE_BAD_SCALARS)
def test_bridge_refuses_a_bad_chain_drag_diameter(rows, key, bad):
    (case,) = expand_cases([rows["orcina-a02-steep-s"]], waves=WAVES, vessel_offsets_m=[0.0])
    case["geometry"]["arch_moorings"]["line_type"][key] = bad
    with pytest.raises((TypeError, ValueError)):
        to_modular_spec(case)


def test_bridge_chain_cd_on_numpy_diameters(rows):
    # Cd_OD = 2.6 * 0.05 / 0.0945 = 1.375661375661376; NumPy inputs give the same.
    (case,) = expand_cases([rows["orcina-a02-steep-s"]], waves=WAVES, vessel_offsets_m=[0.0])
    case["geometry"]["arch_moorings"]["line_type"]["normal_drag_diameter_m"] = np.float64(0.05)
    chain = next(t for t in to_modular_spec(case)["riser"]["line_types"]
                 if t["name"] == "lt_chain")
    assert chain["drag_coefficient"] == pytest.approx(1.375661375661376, rel=1e-12)


@pytest.mark.parametrize("row_id, model", [
    ("orcina-a02-steep-s", "A02 Steep S"), ("orcina-a02-steep-s-west", "A02 Steep S"),
    ("orcina-a02-pliant-s", "A02 Pliant S"), ("orcina-a02-pliant-s-west", "A02 Pliant S"),
])
def test_arch_attitude_is_carried_to_the_written_buoy(rows, tmp_path, row_id, model):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

    held_path = MODEL.parents[1] / model / "includes" / "08_buoys.yml"
    (held,) = yaml.safe_load(held_path.read_text(encoding="utf-8"))["6DBuoys"]
    assert held["InitialAttitude"] == HELD_ATTITUDE
    row = rows[row_id]
    assert row["arch_buoy"]["buoy_initial_attitude_deg"] == HELD_ATTITUDE
    case, spec = _spec(row)
    (buoy,) = spec.riser.buoys
    assert buoy.attitude == HELD_ATTITUDE
    out = tmp_path / case["case_id"]
    ModularModelGenerator.from_spec(spec).generate(out)
    (written,) = yaml.safe_load(
        (out / "includes" / "06_riser_buoys.yml").read_text())["6DBuoys"]
    assert written["InitialAttitude"] == HELD_ATTITUDE


def test_extract_row_reads_the_arch_attitude():
    got = _frc.extract_row(MODEL.parent, '10" upper East', lower_line_name='10" lower East')
    assert got["arch_buoy"]["buoy_initial_attitude_deg"] == HELD_ATTITUDE


BAD_ATTITUDES = [
    pytest.param([0.0, 0.0, float("nan")], id="nan"),
    pytest.param([0.0, True, 10.0], id="bool"),
    pytest.param([0.0, None, 10.0], id="none"),
    pytest.param([0.0, "1", 10.0], id="text"),
    pytest.param([0.0, 1j, 10.0], id="complex"),
    pytest.param([0.0, np.timedelta64(1, "s"), 10.0], id="numpy-timedelta"),
    pytest.param([0.0, 10.0], id="two-entries"),
    pytest.param(None, id="missing"),
]


@pytest.mark.parametrize("bad", BAD_ATTITUDES)
def test_bridge_refuses_a_bad_arch_attitude(rows, bad):
    (case,) = expand_cases([rows["orcina-a02-steep-s"]], waves=WAVES, vessel_offsets_m=[0.0])
    if bad is None:
        del case["geometry"]["arch_buoy"]["buoy_initial_attitude_deg"]
    else:
        case["geometry"]["arch_buoy"]["buoy_initial_attitude_deg"] = bad
    with pytest.raises((KeyError, TypeError, ValueError)):
        to_modular_spec(case)


# At extraction '1' is YAML 1.2 number text (read as 1.0); malformed text is refused.
EXTRACTION_BAD_ATTITUDES = [
    *[p for p in BAD_ATTITUDES if p.id != "text"],
    pytest.param([0.0, "1 deg", 10.0], id="text-with-unit"),
    pytest.param([0.0, "abc", 10.0], id="malformed-text"),
    pytest.param([0.0, "1_0", 10.0], id="underscore-text"),
]


@pytest.mark.parametrize("bad", EXTRACTION_BAD_ATTITUDES)
def test_arch_buoy_extraction_refuses_a_bad_attitude(bad):
    (buoy,) = _example("08_buoys.yml")["6DBuoys"]
    if bad is None:
        del buoy["InitialAttitude"]
    else:
        buoy["InitialAttitude"] = bad
    with pytest.raises((TypeError, ValueError)):
        _frc._arch_buoy(buoy)


def test_schema_requires_the_arch_attitude(tmp_path):
    from digitalmodel.data_systems.engineering_databases import CatalogueValidationError

    target = tmp_path / "db"
    _shutil.copytree(DATABASE_DIR, target)
    data = _json.loads((target / "data.json").read_text(encoding="utf-8"))
    row = next(r for r in data["records"] if r["id"] == "orcina-a02-steep-s")
    del row["arch_buoy"]["buoy_initial_attitude_deg"]
    (target / "data.json").write_text(_json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError):
        load_flexible_rows(target)


# Round 2 of the second reader: YAML 1.2 scientific notation in buoy and mooring
# coordinates. PyYAML (YAML 1.1) loads 1.24215170976777e2 and 5e-2 as text.
YAML12_EDITS = [
    pytest.param("08_buoys.yml", "  - 124.215170976777\n", "  - 1.24215170976777e2\n",
                 id="buoy-position"),
    pytest.param("08_buoys.yml", "  - 10\n  Mass:", "  - 1e1\n  Mass:", id="buoy-attitude"),
    pytest.param("07_lines.yml", "      - 124.873911921651\n", "      - 1.24873911921651e2\n",
                 id="tether-end-a"),
    pytest.param("07_lines.yml", "      - 138.925758599283\n", "      - 1.38925758599283e2\n",
                 id="tether-end-b"),
]


@pytest.mark.parametrize("part, old, new", YAML12_EDITS)
def test_extract_row_reads_yaml12_scientific_coordinates(tmp_path, part, old, new):
    held = _frc.extract_row(MODEL.parent, '10" upper East', lower_line_name='10" lower East')
    source = tmp_path / "A02 Steep S"
    _shutil.copytree(MODEL.parent, source)
    path = source / "includes" / part
    text = path.read_text(encoding="utf-8")
    assert text.count(old) >= 1
    path.write_text(text.replace(old, new), encoding="utf-8")
    got = _frc.extract_row(source, '10" upper East', lower_line_name='10" lower East')
    assert got == held


def test_arch_buoy_reads_yaml12_attitude_text():
    (buoy,) = _example("08_buoys.yml")["6DBuoys"]
    buoy["InitialAttitude"] = ["5e-2", -1.7634032629383, 10]
    assert _frc._arch_buoy(buoy)["buoy_initial_attitude_deg"] == [0.05, -1.7634032629383, 10.0]


def test_arch_moorings_reads_yaml12_azimuth_and_declination():
    lines, types = _moorings_inputs()
    held = _frc._arch_moorings(lines, types, "Arch")
    tether = next(item for item in lines if item["Name"] == "Tether E")
    end_b = tether[CONNECTION][1]
    end_b[4], end_b[5] = "1e1", "1.8e2"
    got = _frc._arch_moorings(lines, types, "Arch")
    assert got == held


@pytest.mark.parametrize("bad", ["1 m", "abc", "1_0", "", None, True, float("nan"),
                                 np.timedelta64(1, "s"), 1j])
def test_arch_moorings_refuses_a_bad_tether_coordinate(bad):
    lines, types = _moorings_inputs()
    tether = next(item for item in lines if item["Name"] == "Tether E")
    tether[CONNECTION][0][1] = bad
    with pytest.raises((TypeError, ValueError)):
        _frc._arch_moorings(lines, types, "Arch")


# Cd and Ca must be numbers: unlike the other chain inputs, YAML 1.2 float text
# is refused for them (as on main); the docstring says so (second-reader round 2).
@pytest.mark.parametrize("key", ["Cd", "Ca"])
@pytest.mark.parametrize("index", [0, 2])
@pytest.mark.parametrize("text", ["5e-2", "1.0", "abc"])
def test_arch_moorings_refuses_text_cd_and_ca(key, index, text):
    lines, types = _moorings_inputs()
    _chain(types)[key][index] = text
    with pytest.raises(ValueError, match="numeric Cd and Ca only"):
        _frc._arch_moorings(lines, types, "Arch")
