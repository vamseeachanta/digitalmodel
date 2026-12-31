"""Standard seawater 31 to 50 degC, ITTC 7.5-02-01-03 (2011, rev. 02) Appendix B (#7314).

Spot values were read from Appendix B (pages 39 to 45 of 45) of the free ITTC
PDF: absolute salinity SA = 35.16504 g/kg, 0.1 to 50 degC in 0.1 degC steps.
Only the whole-degree rows above Table 3 (31 to 50 degC) are held.
"""

import pytest

from digitalmodel.data_systems.engineering_databases import load_seawater_properties
from digitalmodel.data_systems.seawater_properties import (
    DEFAULT_CATALOGUE,
    NOT_ESTABLISHED,
    seawater_at,
    seawater_environment_cases,
)

# Temperature degC: (density kg/m3, dynamic viscosity Pa s, kinematic viscosity m2/s,
# vapour pressure MPa, PDF page), Appendix B.
APPENDIX_B = {
    31: (1021.4238, 0.000843, 8.2551e-07, 4.4048e-03, 39),
    35: (1019.9727, 0.000778, 7.6285e-07, 5.5138e-03, 41),
    40: (1018.0142, 0.000708, 6.9503e-07, 7.2337e-03, 42),
    45: (1015.9115, 0.000647, 6.3679e-07, 9.3985e-03, 43),
    50: (1013.6839, 0.000594, 5.8637e-07, 1.2099e-02, 45),
}


def test_appendix_b_holds_twenty_whole_degree_rows_above_table_3():
    rows = load_seawater_properties(DEFAULT_CATALOGUE, table="Appendix B")
    assert [row["temperature_c"] for row in rows] == [float(t) for t in range(31, 51)]
    assert all(row["absolute_salinity_g_kg"] == 35.16504 for row in rows)
    assert all(row["citation"]["table"] == "Appendix B" for row in rows)


@pytest.mark.parametrize("temperature", sorted(APPENDIX_B))
def test_spot_values_match_appendix_b(temperature):
    rho, mu, nu, pv, _page = APPENDIX_B[temperature]
    row = seawater_at(float(temperature))
    assert row["citation"]["table"] == "Appendix B"
    assert row["density_kg_m3"] == pytest.approx(rho, rel=0, abs=1e-9)
    assert row["dynamic_viscosity_pa_s"] == pytest.approx(mu, rel=0, abs=1e-12)
    assert row["kinematic_viscosity_m2_s"] == pytest.approx(nu, rel=0, abs=1e-15)
    assert row["vapour_pressure_mpa"] == pytest.approx(pv, rel=0, abs=1e-12)


def test_table_3_rows_keep_their_table():
    assert seawater_at(30.0)["citation"]["table"] == "Table 3"


@pytest.mark.parametrize("temperature", [30.5, 50.5, 51.0])
def test_untabulated_temperature_is_still_not_established(temperature):
    with pytest.raises(ValueError, match=NOT_ESTABLISHED):
        seawater_at(temperature)


def test_case_source_names_the_table_of_each_row():
    cases = seawater_environment_cases(temperatures_c=[30.0, 35.0], water_depths_m=[50.0])
    sources = [case["environment"]["water"]["source"] for case in cases]
    assert sources == [
        "ITTC 7.5-02-01-03 (2011) Table 3",
        "ITTC 7.5-02-01-03 (2011) Appendix B",
    ]
    assert cases[1]["environment"]["water"]["density_kg_m3"] == 1019.9727
