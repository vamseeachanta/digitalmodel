"""Flexible jumper cases to OrcaFlex modular-generator specs (#7302).

Rows: the public OrcaFlex example A03 "Jumper to high tower", converted copy
in docs/domains/orcaflex/examples/modular/A03/A03 Jumper to high tower/
includes/ (07_lines.yml 'Product N Out', 08_buoys.yml 'Top Can',
03_environment.yml power-law current 1.5 m/s surface, 0.45 m/s seabed,
exponent 7). The bridge holds the tower can fixed at its initial position.
"""

from __future__ import annotations

import copy
import math

import pytest
import yaml

from digitalmodel.riser_database.flexible_jumper_cases import (
    DATABASE_DIR,
    end_positions_m,
    expand_cases,
    load_jumper_rows,
    to_modular_spec,
)

SEA_STATES = [
    {"name": "source"},
    {"name": "h4", "trains": [{"height_m": 4.0, "period_s": 10.0, "direction_deg": 270.0}]},
]


@pytest.fixture(scope="module")
def cases():
    return expand_cases(load_jumper_rows(DATABASE_DIR), sea_states=SEA_STATES,
                        vessel_offsets_m=[0.0, 20.0])


def _spec(case):
    from digitalmodel.solvers.orcaflex.modular_generator.schema import ProjectInputSpec

    return ProjectInputSpec.model_validate(to_modular_spec(case))


def test_every_case_validates_as_a_modular_spec(cases):
    assert len(cases) == 20
    for case in cases:
        spec = _spec(case)
        (line,) = spec.riser.lines
        assert line.get_total_length() == pytest.approx(case["geometry"]["total_length_m"])


def test_end_b_is_the_can_connection_held_fixed(cases):
    case = cases[0]  # production jumper, source sea state, no offset
    (line,) = _spec(case).riser.lines
    end_b = line.end_b
    assert end_b.type.value == "fixed"
    # Top Can initial position + connection on the can (A03 08_buoys.yml, 07_lines.yml).
    assert end_b.position == pytest.approx([288.819479118465 - 5.0,
                                            0.0159878659499251 + 2.80031261898868,
                                            -61.262885511286 + 20.4997919678959])
    assert end_b.position == pytest.approx(end_positions_m(case["geometry"])[1])
    assert (end_b.azimuth, end_b.declination) == (0.0, 30.0)
    assert math.isinf(end_b.bending_stiffness)
    assert line.end_a.type.value == "vessel"
    assert line.end_a.bending_stiffness == 0.0
    assert line.end_a.declination == 150.0


def test_units_and_environment(cases):
    case = cases[0]
    spec = _spec(case)
    lt = next(t for t in spec.riser.line_types if t.description == "Production Jumper")
    # A03 05_line_types.yml: 0.1805 te/m, EA 46.3e3 kN, EI 46.7 kN.m2.
    assert lt.mass_per_length == pytest.approx(0.1805)
    assert lt.axial_stiffness == pytest.approx(46.3e3)
    assert lt.bending_stiffness == pytest.approx(46.7)
    assert lt.min_bend_radius is None
    env = spec.environment
    assert env.water.depth == 1350.0
    assert [(t.height, t.period, t.direction) for t in env.waves.trains] == [
        (7.5, 16.0, 270.0), (3.0, 9.0, 0.0)]
    assert env.current.speed == 1.5
    assert env.raw_properties["VerticalCurrentVariationMethod"] == "Power law"
    assert env.raw_properties["CurrentSpeedAtSeabed"] == 0.45
    assert env.raw_properties["CurrentExponent"] == 7.0
    assert spec.riser.vessel.position[0] == 93.0
    shifted = _spec(cases[1])
    assert shifted.riser.vessel.position[0] == 113.0


def test_generated_model_holds_the_fixed_end_and_power_law_current(cases, tmp_path):
    from digitalmodel.solvers.orcaflex.modular_generator import ModularModelGenerator

    out = tmp_path / "jumper"
    ModularModelGenerator.from_spec(_spec(cases[0])).generate(out)
    includes = {p.name: p.read_text() for p in (out / "includes").glob("*.yml")}
    lines = yaml.safe_load(includes["07_riser_lines.yml"])["Lines"]
    (line,) = lines
    stiff = next(v for k, v in line.items() if k.startswith("ConnectionxBendingStiffness"))
    assert stiff[0][0] == 0
    assert stiff[1][0] == "Infinity"
    conn = next(v for k, v in line.items() if k.startswith("Connection, "))
    assert conn[1][:4] == ["Fixed", pytest.approx(283.819479118465),
                           pytest.approx(2.816300484938605), pytest.approx(-40.7630935433901)]
    environment = next(yaml.safe_load(text) for text in includes.values()
                       if "VerticalCurrentVariationMethod" in text)["Environment"]
    assert environment["VerticalCurrentVariationMethod"] == "Power law"
    assert environment["CurrentSpeedAtSurface"] == 1.5
    assert environment["CurrentSpeedAtSeabed"] == 0.45
    assert environment["CurrentExponent"] == 7.0


@pytest.mark.parametrize("bad", [None, True, "3", math.nan, math.inf, 0, -1])
def test_bad_section_refused_after_neutral_case_edit(cases, bad):
    case = copy.deepcopy(cases[-1])
    case["geometry"]["sections"][0]["length_m"] = bad
    with pytest.raises((TypeError, ValueError), match="length_m"):
        to_modular_spec(case)
