"""F06 spool piece example dimensions (#7301, public example row).

Comparator: the spot values were read by hand from the public Orcina F06
"Spool piece manoeuvring" model held in
docs/domains/orcaflex/examples/modular/F06/ (OrcaFlex SI units: te/m^3, kPa).
Bend radius is arc length / bend angle; 1.28648 m over 90 deg is 0.819 m,
which is 3.000 OD for the 0.273 m pipe.
"""

import math
import shutil

import pytest
import yaml

from digitalmodel.subsea.jumper_tools.f06_example_spool import (
    EXAMPLE,
    f06_section,
    read_f06_spool,
)
from digitalmodel.subsea.jumper_tools.jumper_cases import expand_cases
from digitalmodel.subsea.jumper_tools.jumper_section_properties import (
    SectionInputs,
    calculate_section_properties,
)

# Standard acceleration of gravity, 9.80665 m/s^2 (3rd CGPM, 1901); the F06
# files state no gravity, so the tests pass it in.
G = 9.80665
STRAIGHTS = [0.781, 1.562, 2.962, 16.362, 0.362, 2.362, 2.781]


@pytest.fixture(scope="module")
def spool():
    return read_f06_spool()


def test_pipe_spot_values(spool):
    pipe = spool["pipe"]
    assert pipe["od_m"] == 0.273
    assert pipe["id_m"] == 0.242824
    assert pipe["wt_m"] == pytest.approx(0.015088, rel=1e-12)
    assert spool["material"]["steel_density_kg_m3"] == pytest.approx(7850.0, rel=1e-12)
    assert spool["material"]["youngs_modulus_pa"] == pytest.approx(212e9, rel=1e-12)
    assert spool["material"]["poisson_ratio"] == 0.293
    assert spool["material"]["smys_pa"] == pytest.approx(360e6, rel=1e-12)
    assert spool["water_depth_m"] == 100.0
    assert spool["seawater_density_kg_m3"] == 1025.0
    assert spool["contents"] == "free flooding"


def test_leg_sequence(spool):
    legs = spool["legs"]
    straights = [leg["length_m"] for leg in legs if leg["kind"] == "straight"]
    bends = [leg for leg in legs if leg["kind"] == "bend"]
    assert straights == STRAIGHTS
    assert len(bends) == 6
    assert [leg["kind"] for leg in legs] == ["straight", "bend"] * 6 + ["straight"]
    for bend in bends:
        assert bend["length_m"] == 1.28648
        assert bend["bend_angle_deg"] == 90.0
        assert bend["bend_radius_m"] == pytest.approx(1.28648 / (math.pi / 2), rel=1e-12)
    # Bend axis directions as the model gives them (deg, OrcaFlex pre-bend axis).
    assert [b["bend_axis_direction_deg"] for b in bends] == [0.0, 0.0, 190.0, 190.0,
                                                             110.0, 110.0]


def test_totals(spool):
    totals = spool["totals"]
    assert totals["developed_length_m"] == pytest.approx(sum(STRAIGHTS) + 6 * 1.28648)
    assert totals["developed_length_m"] == pytest.approx(34.89088, abs=1e-9)
    assert totals["bend_radius_over_od"] == pytest.approx(3.000, abs=5e-4)


def test_section_matches_the_section_engine(spool):
    section = f06_section(spool, gravity_m_s2=G)
    assert section["source"].startswith("Orcina example F06")
    assert section["contents_density_kg_m3"] == 1025.0  # free flooding: seawater bore
    assert section["coating_thickness_m"] == 0.0
    props = calculate_section_properties(SectionInputs(
        outer_diameter_m=0.273, wall_thickness_m=0.015088, coating_thickness_m=0.0,
        pipe_density_kg_m3=7850.0, coating_density_kg_m3=0.0, contents_density_kg_m3=1025.0,
        water_density_kg_m3=1025.0, youngs_modulus_pa=212e9, gravity_m_s2=G))
    # Hand value: steel area 0.012225 m^2 x (7850 - 1025) kg/m^3 x g (flooded bore).
    steel_area = math.pi / 4 * (0.273**2 - 0.242824**2)
    assert props.submerged_weight_n_m == pytest.approx(steel_area * (7850 - 1025) * G, rel=1e-9)
    cases = expand_cases(families=["inverted_u"],
                         pipes=[{"name": "f06", "od_m": 0.273, "wt_m": spool["pipe"]["wt_m"]}],
                         spans_m=[10.0, 16.362, 20.0], leg_heights_m=[2.962, 4.0],
                         section=section)
    assert len(cases) == 3 * 2
    assert cases[0]["material"]["section"]["submerged_weight_n_m"] == pytest.approx(
        props.submerged_weight_n_m, rel=1e-9)


def test_gravity_is_required(spool):
    with pytest.raises(ValueError, match="gravity"):
        f06_section(spool, gravity_m_s2=-1.0)


@pytest.fixture
def includes(tmp_path):
    return shutil.copytree(EXAMPLE / "includes", tmp_path / "includes")


def test_coated_spool_weight(includes):
    path = includes / "05_line_types.yml"
    data = yaml.safe_load(path.read_text())
    for pipe in data["LineTypes"]:
        if "CoatingThickness" in pipe:
            pipe.update(CoatingThickness=0.005, CoatingMaterialDensity=1.2)
    path.write_text(yaml.safe_dump(data))
    row = read_f06_spool(includes.parent)
    cases = expand_cases(
        families=["inverted_u"],
        pipes=[{"name": "f06", "od_m": 0.273, "wt_m": row["pipe"]["wt_m"]}],
        spans_m=[10.0, 16.362, 20.0], leg_heights_m=[2.962, 4.0],
        section=f06_section(row, gravity_m_s2=G))
    # F06 flooded steel plus a synthetic 1.2 te/m³ coating, both net of water.
    steel = math.pi / 4 * (0.273**2 - 0.242824**2)
    coating = math.pi * 0.005 * (0.273 + 0.005)
    weight = G * (steel * (7850 - 1025) + coating * (1200 - 1025))
    assert [c["material"]["section"]["submerged_weight_n_m"] for c in cases] == pytest.approx(
        [weight] * 6)


def test_coating_without_density_is_refused(includes):
    path = includes / "05_line_types.yml"
    path.write_text(path.read_text().replace("CoatingThickness: 0", "CoatingThickness: 0.005"))
    with pytest.raises(ValueError, match="CoatingMaterialDensity"):
        read_f06_spool(includes.parent)


@pytest.mark.parametrize("bend", [[None, 0], [], [math.nan, 0], [90], [90, None]])
def test_incomplete_bend_is_refused(includes, bend):
    path = includes / "07_lines.yml"
    data = yaml.safe_load(path.read_text())
    spool = next(line for line in data["Lines"] if line["Name"] == "Spool")
    rows = next(v for k, v in spool.items() if k.startswith("LineType, Length,"))
    rows[1][3:] = bend
    path.write_text(yaml.safe_dump(data))
    with pytest.raises(ValueError, match="bend"):
        read_f06_spool(includes.parent)


@pytest.mark.parametrize("length", ["12:30", "12:30:00.5", "0", "-1", ".nan", ".inf", "null", "true"])
def test_bad_length_is_refused(includes, length):
    path = includes / "07_lines.yml"
    path.write_text(path.read_text().replace("- 0.781", f"- {length}", 1))
    with pytest.raises(ValueError, match="length"):
        read_f06_spool(includes.parent)
