"""Standard seawater properties, ITTC 7.5-02-01-03 (2011, rev. 02) Table 3 (#7314).

Spot values were read from Table 3 (Sec. 3.1, page 8 of 45) of the free ITTC
PDF: absolute salinity SA = 35.16504 g/kg, 1 to 30 degC in 1 degC steps.
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_seawater_properties,
)
from digitalmodel.data_systems.seawater_properties import (
    DEFAULT_CATALOGUE,
    NOT_ESTABLISHED,
    seawater_at,
    seawater_environment_cases,
)

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "seawater_properties"
# Temperature degC: (density kg/m3, dynamic viscosity Pa s, kinematic viscosity m2/s,
# vapour pressure MPa), Table 3.
TABLE_3 = {
    1: (1028.0941, 0.001843, 1.7926e-06, 6.4363e-04),
    4: (1027.8336, 0.001671, 1.6262e-06, 7.9689e-04),
    10: (1027.0000, 0.001397, 1.3604e-06, 1.2030e-03),
    15: (1026.0210, 0.001220, 1.1892e-06, 1.6709e-03),
    20: (1024.8103, 0.001077, 1.0508e-06, 2.2914e-03),
    25: (1023.3873, 0.000959, 9.3713e-07, 3.1050e-03),
    30: (1021.7694, 0.000861, 8.4253e-07, 4.1600e-03),
}


def test_catalogue_is_the_default_and_holds_thirty_rows_of_table_3():
    assert DEFAULT_CATALOGUE == CATALOGUE
    rows = load_seawater_properties(CATALOGUE)
    assert [row["temperature_c"] for row in rows] == [float(t) for t in range(1, 31)]
    assert all(row["absolute_salinity_g_kg"] == 35.16504 for row in rows)
    assert all(row["citation"]["table"] == "Table 3" for row in rows)


@pytest.mark.parametrize("temperature", sorted(TABLE_3))
def test_spot_values_match_table_3(temperature):
    rho, mu, nu, pv = TABLE_3[temperature]
    row = seawater_at(float(temperature))
    assert row["density_kg_m3"] == pytest.approx(rho, rel=0, abs=1e-9)
    assert row["dynamic_viscosity_pa_s"] == pytest.approx(mu, rel=0, abs=1e-12)
    assert row["kinematic_viscosity_m2_s"] == pytest.approx(nu, rel=0, abs=1e-15)
    assert row["vapour_pressure_mpa"] == pytest.approx(pv, rel=0, abs=1e-12)


def test_temperature_outside_table_is_not_established():
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        seawater_at(0.0)
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        seawater_at(15.5)


def _copy(tmp_path):
    target = tmp_path / "seawater_properties"
    shutil.copytree(CATALOGUE, target)
    return target


def _edit(directory, index, key, value):
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    document["records"][index][key] = value
    path.write_text(json.dumps(document), encoding="utf-8")


@pytest.mark.parametrize("index, temperature", [(29, 50), (0, 1.5)])
def test_table_3_refuses_temperatures_outside_its_grid(tmp_path, index, temperature):
    directory = _copy(tmp_path)
    _edit(directory, index, "temperature_c", temperature)
    with pytest.raises(CatalogueValidationError, match="temperature_c"):
        load_seawater_properties(directory)


@pytest.mark.parametrize("table", ["Table 3", "Appendix B"])
def test_uniform_salinity_must_be_standard_for_temperature_tables(tmp_path, table):
    path = _copy(tmp_path) / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    ids = {row["id"] for row in load_seawater_properties(CATALOGUE, table=table)}
    for row in document["records"]:
        if row["id"] in ids:
            row["absolute_salinity_g_kg"] = 42.0
    path.write_text(json.dumps(document), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="salinity"):
        load_seawater_properties(path.parent, table=table)


def test_kinematic_viscosity_must_equal_mu_over_rho_to_print_rounding(tmp_path):
    directory = _copy(tmp_path)
    # 15 degC: nu = 1.1892e-6; 1.1900e-6 x 1026.021 differs from mu by 9.7e-7 Pa s.
    _edit(directory, 14, "kinematic_viscosity_m2_s", 1.1900e-06)
    with pytest.raises(CatalogueValidationError, match="mu / rho"):
        load_seawater_properties(directory)


def test_density_must_fall_with_temperature(tmp_path):
    directory = _copy(tmp_path)
    # 21 degC row raised above the 20 degC density (1024.8103), nu kept at mu / rho.
    _edit(directory, 20, "density_kg_m3", 1025.2)
    _edit(directory, 20, "kinematic_viscosity_m2_s", 1.0252e-06)
    with pytest.raises(CatalogueValidationError, match="density_kg_m3"):
        load_seawater_properties(directory)


def test_worked_matrix_three_temperatures_by_three_depths():
    cases = seawater_environment_cases(
        temperatures_c=[4.0, 15.0, 30.0], water_depths_m=[100.0, 500.0, 1500.0]
    )
    assert len(cases) == 9
    first = cases[0]
    assert first["case_id"] == "sw-t4-d100"
    water = first["environment"]["water"]
    assert water["depth_m"] == 100.0
    assert water["density_kg_m3"] == 1027.8336
    assert water["kinematic_viscosity_m2_s"] == 1.6262e-06
    assert water["absolute_salinity_g_kg"] == 35.16504
    assert water["source"] == "ITTC 7.5-02-01-03 (2011) Table 3"
    assert {c["environment"]["water"]["temperature_c"] for c in cases} == {4.0, 15.0, 30.0}


def test_fractional_depths_keep_distinct_case_ids():
    cases = seawater_environment_cases(temperatures_c=[15.0], water_depths_m=[100.1, 100.4])
    assert [c["case_id"] for c in cases] == ["sw-t15-d100.1", "sw-t15-d100.4"]
    with pytest.raises(ValueError, match="must not repeat"):
        seawater_environment_cases(temperatures_c=[15.0], water_depths_m=[100.0, 100.0])
