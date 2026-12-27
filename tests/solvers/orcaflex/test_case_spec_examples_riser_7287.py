"""OrcaFlex riser example in data/case_spec_examples (#7287).

Comparator: the cited SCR catalogue row ``a05-semisub-flexjoint`` of
``data/scr_configurations`` (public Orcina A05 "Catenary with semisub" model,
converted to SI there) and the closed-form steel section of
``digitalmodel.data_systems.scr_cases.line_type``. The example changes units
only (kg to te, N to kN, Pa to kPa, N/m/m2 to kN/m/m2). Spot values: OD
0.243774976 m over the coating (9.125 in steel + 2 x 0.019685 ft), stress OD
0.231775 m (9.125 in), ID 0.180975 m, line length 3233.928 m (10610 ft),
water depth 1999.488 m (6560 ft), wave height 7.62 m (25 ft), period 14 s.
"""

from __future__ import annotations

import json
import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems.scr_cases import line_type, scr_row
from digitalmodel.parametrics.case_spec import full_factorial
from digitalmodel.parametrics.case_spec_examples import (
    DATA_DIR,
    CaseSpecExampleError,
    example_case,
    load_case_spec_examples,
)
from digitalmodel.parametrics.case_spec_orcaflex import to_modular_spec

ROOT = Path(__file__).resolve().parents[3]
A05 = (ROOT / "docs/domains/orcaflex/examples/modular/A05/A05 Catenary with semisub"
       / "includes")
EXAMPLE = "orcaflex_scr_a05_semisub_bare_pipe"
FT = 0.3048


def _case():
    return example_case(EXAMPLE)


def test_line_type_equals_the_catalogue_section_in_orcaflex_units():
    row = scr_row("a05-semisub-flexjoint")
    ref = line_type(row)
    (lt,) = _case()["line_types"]
    # OD over the coating (buoyancy and drag diameter); steel OD as stress OD
    assert lt["outer_diameter_m"] == pytest.approx(
        ref["outer_diameter_m"] + 2 * ref["coating_thickness_m"], rel=1e-12)
    assert lt["outer_diameter_m"] == pytest.approx(0.243774976, rel=1e-12)
    assert lt["stress_od_m"] == pytest.approx(0.231775, rel=1e-12)
    assert lt["stress_id_m"] == pytest.approx(0.180975, rel=1e-12)
    assert lt["inner_diameter_m"] == pytest.approx(0.180975, rel=1e-12)
    assert lt["mass_per_length_te_m"] == pytest.approx(
        (ref["steel_mass_kg_per_m"] + ref["coating_mass_kg_per_m"]) / 1e3, rel=1e-9)
    assert lt["axial_stiffness_kn"] == pytest.approx(ref["axial_stiffness_n"] / 1e3, rel=1e-9)
    assert lt["bending_stiffness_kn_m2"] == pytest.approx(
        ref["bending_stiffness_n_m2"] / 1e3, rel=1e-9)
    assert lt["poisson_ratio"] == 0.3
    # closed form, independent of scr_cases: steel annulus at 7850 kg/m3
    steel = 7850.0 * math.pi / 4 * (0.231775**2 - 0.180975**2)
    assert steel == pytest.approx(129.27, abs=0.01)


def test_geometry_and_environment_equal_the_catalogue_row():
    row = scr_row("a05-semisub-flexjoint")
    case = _case()
    (line,) = case["structure"]["lines"]
    assert sum(s["length_m"] for s in line["sections"]) == pytest.approx(row["line_length_m"])
    assert line["end_a"]["declination_deg"] == row["hang_off_declination_deg"]
    assert line["contents"]["density_te_m3"] == pytest.approx(
        row["contents_density_kg_per_m3"] / 1e3, rel=1e-12)
    assert line["contents"]["pressure_kpa"] == pytest.approx(
        row["contents_pressure_pa"] / 1e3, rel=1e-12)
    env = case["environment"]
    assert env["water_depth_m"] == pytest.approx(row["water_depth_m"])
    assert env["water_density_te_m3"] == pytest.approx(row["seawater_density_kg_per_m3"] / 1e3)
    assert env["wave"]["height_m"] == pytest.approx(row["wave_height_m"])
    assert env["wave"]["period_s"] == row["wave_period_s"]
    assert env["seabed"]["normal_stiffness_kn_m_m2"] == pytest.approx(
        row["seabed_normal_stiffness_pa_per_m"] / 1e3)
    assert env["seabed"]["shear_stiffness_kn_m_m2"] == pytest.approx(
        row["seabed_shear_stiffness_pa_per_m"] / 1e3)


def test_end_positions_are_the_a05_connections_in_metres():
    lines = yaml.safe_load((A05 / "07_lines.yml").read_text(encoding="utf-8"))["Lines"]
    (src,) = [x for x in lines if x["Name"] == "Riser with Flexjoint"]
    conn = next(v for k, v in src.items() if k.startswith("Connection,"))
    (line,) = _case()["structure"]["lines"]
    assert line["end_a"]["position_m"] == pytest.approx([c * FT for c in conn[0][1:4]])
    assert line["end_b"]["position_m"] == pytest.approx([c * FT for c in conn[1][1:4]])
    assert line["end_b"]["declination_deg"] == conn[1][5]
    assert conn[1][4] % 360 == line["end_b"]["azimuth_deg"] == 0
    vessels = yaml.safe_load((A05 / "06_vessels.yml").read_text(encoding="utf-8"))["Vessels"]
    vessel = _case()["structure"]["vessel"]
    assert vessel["position_m"] == pytest.approx([c * FT for c in vessels[0]["InitialPosition"]])
    # the source trims the vessel -2 deg; the riser vessel builder emits the heading only
    assert vessels[0]["Orientation"] == [0, -2, 0]
    assert vessel["orientation_deg"] == [0, 0, 0]


def test_example_is_cited_and_bridges_to_a_modular_spec():
    ex = load_case_spec_examples()[EXAMPLE]
    assert ex.value_sources["line_types.0.outer_diameter_m"]["source_id"] == "S01"
    assert "structure.lines.0.sections.0.segment_length_m" in ex.example_inputs
    spec = to_modular_spec(_case())
    assert spec.metadata.structure == "riser"
    assert spec.riser.line_types[0].outer_diameter == pytest.approx(0.243774976)
    assert spec.riser.line_types[0].stress_od == pytest.approx(0.231775)
    assert spec.environment.water.depth == pytest.approx(1999.488)


def test_worked_matrix_bridges_every_case():
    cases = full_factorial(_case(), {
        "environment.wave.height_m": [4.0, 7.62, 10.0],
        "structure.lines.0.sections.0.segment_length_m": [5.0, 15.0],
    })
    assert len(cases) == 6
    assert len({c["case_id"] for c in cases}) == 6
    heights = sorted(to_modular_spec(c).environment.waves.trains[0].height for c in cases)
    assert heights == pytest.approx([4.0, 4.0, 7.62, 7.62, 10.0, 10.0])


def test_loader_refuses_a_case_the_generator_refuses(tmp_path):
    # to_modular_dict accepts a pitched vessel; the generator's field check does not
    target = tmp_path / "case_spec_examples"
    shutil.copytree(DATA_DIR, target)
    path = target / "data.json"
    data = json.loads(path.read_text(encoding="utf-8"))
    (ex,) = [e for e in data["examples"] if e["id"] == EXAMPLE]
    ex["case"]["structure"]["vessel"]["orientation_deg"] = [0, -2, 0]
    path.write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CaseSpecExampleError, match="roll and pitch"):
        load_case_spec_examples(target)
