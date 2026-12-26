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


@pytest.mark.parametrize("row_id", ["orcina-a02-pliant-s", "orcina-a02-pliant-s-west"])
def test_pliant_s_rows_with_a_lower_line_tether_are_still_refused(rows, row_id):
    (case,) = expand_cases([rows[row_id]], waves=WAVES, vessel_offsets_m=[0.0])
    with pytest.raises(ValueError, match="seabed tether on the lower line: not established"):
        to_modular_spec(case)
