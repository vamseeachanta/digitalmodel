# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""SCR configuration catalogue, loader and case generator (#7289).

Comparator: every catalogue value is re-read from the public Orcina A05 model
files held in this repository and converted here with exact unit factors
(1 ft = 0.3048 m, 1 lb = 0.45359237 kg, 1 kip = 4448.2216152605 N; NIST SP 811,
2008, Appendix B). Spot values: 9.125 in OD x 1.000 in wall (semisubmersible),
8.625 in OD x 0.750 in wall (spar), SMYS 65 ksi = 448.159 MPa.
"""

import json
import math
import shutil
from pathlib import Path

import pytest
import yaml

from digitalmodel.data_systems import engineering_databases as catalogues
from digitalmodel.data_systems import scr_cases
from digitalmodel.parametrics.case_spec import validate_case_spec

ROOT = Path(__file__).resolve().parents[2]
DIRECTORY = ROOT / "data/scr_configurations"
A05 = ROOT / "docs/domains/orcaflex/examples/modular/A05"
FT, LB, KIP = 0.3048, 0.45359237, 4448.2216152605
INCH = 0.0254
SOURCES = {
    "a05-semisub-flexjoint": ("A05 Catenary with semisub", "Riser with Flexjoint"),
    "a05-semisub-tsj": ("A05 Catenary with semisub", "Riser with TSJ"),
    "a05-spar-flexjoint": ("A05 Catenary with spar", "Riser"),
}


def _model(name, part):
    return yaml.safe_load((A05 / name / "includes" / part).read_text(encoding="utf-8"))


def _expected(row_id):
    name, line_name = SOURCES[row_id]
    env = _model(name, "03_environment.yml")["Environment"]
    types = {t["Name"]: t for t in _model(name, "05_line_types.yml")["LineTypes"]}
    (line,) = [x for x in _model(name, "07_lines.yml")["Lines"] if x["Name"] == line_name]
    connection = next(v for k, v in line.items() if k.startswith("Connection,"))
    pipe = types["Riser Pipe"]
    ksf, pcf, kcf = KIP / FT**2, LB / FT**3, KIP / FT**3
    return {
        "water_depth_m": env["WaterDepth"] * FT,
        "hang_off_declination_deg": connection[0][5],
        "line_length_m": sum(s[1] for s in line["LineType, Length, TargetSegmentLength"]) * FT,
        "od_m": pipe["OD"] * FT,
        "riser_pipe_id_m": pipe["ID"] * FT,
        "flowline_id_m": types["Flowline"]["ID"] * FT,
        "coating_thickness_m": pipe["CoatingThickness"] * FT,
        "coating_density_kg_per_m3": pipe["CoatingMaterialDensity"] * pcf,
        "steel_density_kg_per_m3": pipe["MaterialDensity"] * pcf,
        "youngs_modulus_pa": float(pipe["E"]) * ksf,
        "poisson_ratio": pipe["PoissonRatio"],
        "smys_pa": pipe["APIRP2RDSMYS"] * ksf,
        "contents_density_kg_per_m3": line["ContentsDensity"] * pcf,
        "contents_pressure_pa": line["ContentsPressure"] * ksf,
        "seawater_density_kg_per_m3": env["Density"] * pcf,
        "seabed_normal_stiffness_pa_per_m": env["SeabedNormalStiffness"] * kcf,
        "seabed_shear_stiffness_pa_per_m": env["SeabedShearStiffness"] * kcf,
        "seabed_lateral_friction": pipe["SeabedLateralFrictionCoefficient"],
        "seabed_axial_friction": pipe["SeabedAxialFrictionCoefficient"],
        "wave_height_m": env["WaveTrains"][0]["WaveHeight"] * FT,
        "wave_period_s": env["WaveTrains"][0]["WavePeriod"],
    }


def rows():
    return {row["id"]: row for row in catalogues.load_scr_configurations(DIRECTORY)}


def test_catalogue_loads_with_a_citation_per_row():
    loaded = rows()
    assert sorted(loaded) == sorted(SOURCES)
    for row in loaded.values():
        assert row["status"] == "cited"
        assert row["citation"]["catalogue_number"] == "A05"
        assert row["citation"]["publisher"] == "Orcina Ltd"


@pytest.mark.parametrize("row_id", sorted(SOURCES))
def test_every_value_matches_the_source_model(row_id):
    row = rows()[row_id]
    for key, value in _expected(row_id).items():
        assert row[key] == pytest.approx(value, rel=1e-8), key


def test_spot_values_in_customary_units():
    loaded = rows()
    semi, spar = loaded["a05-semisub-flexjoint"], loaded["a05-spar-flexjoint"]
    assert semi["od_m"] / INCH == pytest.approx(9.125)
    assert (semi["od_m"] - semi["riser_pipe_id_m"]) / 2 / INCH == pytest.approx(1.000)
    assert spar["od_m"] / INCH == pytest.approx(8.625)
    assert (spar["od_m"] - spar["riser_pipe_id_m"]) / 2 / INCH == pytest.approx(0.750)
    assert semi["smys_pa"] == pytest.approx(65_000 * LB * 9.80665 / INCH**2, rel=1e-6)
    assert semi["youngs_modulus_pa"] == pytest.approx(212e9, rel=1e-8)
    assert semi["hang_off_angle_from_vertical_deg"] == 7.0
    assert spar["hang_off_angle_from_vertical_deg"] == 8.0
    assert semi["seabed_normal_stiffness_pa_per_m"] == pytest.approx(5.0e6, rel=1e-6)


def test_line_type_section_properties_by_closed_form():
    lt = scr_cases.line_type(rows()["a05-semisub-flexjoint"])
    od, bore = 9.125 * INCH, 7.125 * INCH
    area = math.pi * (od**2 - bore**2) / 4
    assert lt["wall_thickness_m"] == pytest.approx(0.0254)
    assert lt["steel_mass_kg_per_m"] == pytest.approx(7850.0 * area, rel=1e-8)
    assert lt["axial_stiffness_n"] == pytest.approx(212e9 * area, rel=1e-8)
    assert lt["bending_stiffness_n_m2"] == pytest.approx(212e9 * math.pi * (od**4 - bore**4) / 64, rel=1e-8)
    # Identity A = pi (D - t) t with D = 9.125 in and t = 1.000 in: 129.274 kg/m.
    assert lt["steel_mass_kg_per_m"] == pytest.approx(7850.0 * math.pi * (od - INCH) * INCH, rel=1e-12)
    assert lt["steel_mass_kg_per_m"] == pytest.approx(129.274, abs=0.001)


def test_base_case_spec_is_valid_and_cited():
    spec = scr_cases.base_case_spec("a05-spar-flexjoint")
    validate_case_spec(spec)
    assert spec["basis"]["status"] == "cited"
    assert spec["environment"]["water_depth_m"] == pytest.approx(5900 * FT)
    assert spec["structure"]["line_length_m"] == pytest.approx(9810 * FT)
    assert spec["soil"]["normal_stiffness_n_per_m_per_m2"] == pytest.approx(25 * KIP / FT**3)


def test_worked_matrix_three_depths_two_sea_states_two_sizes():
    lts = [scr_cases.line_type(rows()[r]) for r in ("a05-semisub-flexjoint", "a05-spar-flexjoint")]
    cases = scr_cases.expand_matrix("a05-semisub-flexjoint", {
        "environment.water_depth_m": [1500.0, 1798.32, 1999.488],
        "environment.wave.height_m": [7.62, 27.432],
        "line_types.0": lts,
    })
    assert len(cases) == 12
    assert len({c["case_id"] for c in cases}) == 12
    for case in cases:
        validate_case_spec(case)
        assert case["basis"]["status"] == "synthetic"
        assert case["structure"]["line_length_m"] is None
        assert "not established" in case["structure"]["line_length_note"]
    assert cases[-1]["line_types"][0]["outer_diameter_m"] == pytest.approx(8.625 * INCH)


def test_matrix_without_geometry_axes_keeps_the_cited_length():
    (case,) = scr_cases.expand_matrix("a05-semisub-tsj", {"environment.wave.period_s": [12.0]})
    assert case["structure"]["line_length_m"] == pytest.approx(10610 * FT)


def test_unknown_row_refused():
    with pytest.raises(ValueError, match="no SCR row"):
        scr_cases.scr_row("a05-tlp")


@pytest.mark.parametrize("edit", ["bore", "angle", "synthetic"])
def test_bad_rows_refused(tmp_path, edit):
    directory = tmp_path / "catalogue"
    shutil.copytree(DIRECTORY, directory)
    data = json.loads((directory / "data.json").read_text(encoding="utf-8"))
    row = data["records"][0]
    if edit == "bore":
        row["riser_pipe_id_m"] = row["od_m"]
    elif edit == "angle":
        row["hang_off_angle_from_vertical_deg"] = 6.0
    else:
        row["status"] = "synthetic"
    (directory / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(catalogues.CatalogueValidationError):
        catalogues.load_scr_configurations(directory)
