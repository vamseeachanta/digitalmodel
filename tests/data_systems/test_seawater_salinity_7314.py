"""Seawater at 15 degC by absolute salinity, ITTC 7.5-02-01-03 (2011, rev. 02) Table 4 (#7314).

Spot values were read from Table 4 (Sec. 3.2, page 11 of 45) of the free ITTC
PDF: 15 degC, absolute salinity SA = 10 to 40 g/kg in 1 g/kg steps.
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
    NOT_ESTABLISHED,
    SALINITY_SOURCE,
    seawater_at,
    seawater_at_salinity,
)

ROOT = Path(__file__).resolve().parents[2]
CATALOGUE = ROOT / "data" / "seawater_properties"
# SA g/kg: (density kg/m3, dynamic viscosity Pa s, kinematic viscosity m2/s,
# vapour pressure MPa), Table 4 at 15 degC.
TABLE_4 = {
    10: (1006.7950, 0.001159, 1.1512e-06, 1.6960e-03),
    20: (1014.4192, 0.001182, 1.1653e-06, 1.6861e-03),
    30: (1022.0628, 0.001207, 1.1807e-06, 1.6761e-03),
    35: (1025.8944, 0.001220, 1.1889e-06, 1.6710e-03),
    40: (1029.7328, 0.001233, 1.1974e-06, 1.6660e-03),
}


def test_table_4_holds_thirty_one_rows_at_15_degc():
    rows = load_seawater_properties(CATALOGUE, table="Table 4")
    assert [row["absolute_salinity_g_kg"] for row in rows] == [float(s) for s in range(10, 41)]
    assert all(row["temperature_c"] == 15.0 for row in rows)
    assert all(row["citation"]["table"] == "Table 4" for row in rows)
    assert rows[0]["citation"]["page"].startswith("Page 11 of 45")


def test_default_load_is_still_table_3_only():
    rows = load_seawater_properties(CATALOGUE)
    assert len(rows) == 30
    assert {row["citation"]["table"] for row in rows} == {"Table 3"}


@pytest.mark.parametrize("salinity", sorted(TABLE_4))
def test_spot_values_match_table_4(salinity):
    rho, mu, nu, pv = TABLE_4[salinity]
    row = seawater_at_salinity(float(salinity))
    assert row["temperature_c"] == 15.0
    assert row["density_kg_m3"] == pytest.approx(rho, rel=0, abs=1e-9)
    assert row["dynamic_viscosity_pa_s"] == pytest.approx(mu, rel=0, abs=1e-12)
    assert row["kinematic_viscosity_m2_s"] == pytest.approx(nu, rel=0, abs=1e-15)
    assert row["vapour_pressure_mpa"] == pytest.approx(pv, rel=0, abs=1e-12)


def test_table_4_brackets_the_table_3_row_at_15_degc():
    """Table 3 at 15 degC (SA 35.16504 g/kg) lies between the 35 and 36 g/kg rows of Table 4."""
    standard = seawater_at(15.0)
    low, high = seawater_at_salinity(35.0), seawater_at_salinity(36.0)
    assert low["density_kg_m3"] < standard["density_kg_m3"] < high["density_kg_m3"]
    assert SALINITY_SOURCE == "ITTC 7.5-02-01-03 (2011) Table 4"


@pytest.mark.parametrize("salinity", [9.0, 35.16504, 41.0])
def test_salinity_outside_table_is_not_established(salinity):
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        seawater_at_salinity(salinity)


def _copy(tmp_path):
    target = tmp_path / "seawater_properties"
    shutil.copytree(CATALOGUE, target)
    return target


def _edit_table_4(directory, salinity, key, value):
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    row = next(r for r in document["records"]
               if r["citation_id"].endswith("table-4") and r["absolute_salinity_g_kg"] == salinity)
    row[key] = value
    path.write_text(json.dumps(document), encoding="utf-8")


def test_density_must_rise_with_salinity(tmp_path):
    directory = _copy(tmp_path)
    # 21 g/kg row set below the 20 g/kg density (1014.4192), nu kept at mu / rho.
    _edit_table_4(directory, 21.0, "density_kg_m3", 1014.0)
    _edit_table_4(directory, 21.0, "kinematic_viscosity_m2_s", 1.1686e-06)
    with pytest.raises(CatalogueValidationError, match="density_kg_m3"):
        load_seawater_properties(directory, table="Table 4")


def test_table_4_rows_share_one_temperature(tmp_path):
    directory = _copy(tmp_path)
    _edit_table_4(directory, 25.0, "temperature_c", 16.0)
    with pytest.raises(CatalogueValidationError, match="one temperature"):
        load_seawater_properties(directory, table="Table 4")


@pytest.mark.parametrize("original, salinity", [(10, 9), (10, 10.5), (40, 41)])
def test_table_4_refuses_relabelled_salinity(tmp_path, original, salinity):
    directory = _copy(tmp_path)
    _edit_table_4(directory, original, "absolute_salinity_g_kg", salinity)
    with pytest.raises(CatalogueValidationError, match="Table 4"):
        seawater_at_salinity(salinity, directory)


def test_table_4_refuses_a_uniform_wrong_temperature(tmp_path):
    directory = _copy(tmp_path)
    path = directory / "data.json"
    document = json.loads(path.read_text(encoding="utf-8"))
    for row in document["records"]:
        if row["citation_id"].endswith("table-4"):
            row["temperature_c"] = 25
    path.write_text(json.dumps(document), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="Table 4"):
        seawater_at_salinity(35, directory)


def test_kinematic_viscosity_rule_applies_to_table_4(tmp_path):
    directory = _copy(tmp_path)
    # 30 g/kg: nu = 1.1807e-6; 1.1900e-6 x 1022.0628 differs from mu by 9.3e-6 Pa s.
    _edit_table_4(directory, 30.0, "kinematic_viscosity_m2_s", 1.1900e-06)
    with pytest.raises(CatalogueValidationError, match="mu / rho"):
        load_seawater_properties(directory, table="Table 4")


def test_unknown_table_is_refused():
    with pytest.raises(ValueError, match="table must be one of Table 3, Table 4, Appendix B"):
        load_seawater_properties(CATALOGUE, table="Table 5")
