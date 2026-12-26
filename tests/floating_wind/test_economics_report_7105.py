"""Report revision J, floating_wind.economics_report, worked by hand (#7105).

The synthetic 100 MW project of the module report (CAPEX 4,000 $/kW, OPEX
100 $/kW/yr escalated at 2 %, DECOMEX 200 $/kW, 5 %, 20 years, capacity factor
0.4) is rendered as the LCOE/TOTEX data sheet; every sheet number is recomputed
from closed forms that the engine does not use.
"""

import re

import pytest

from digitalmodel.floating_wind import economics as ec
from digitalmodel.floating_wind import economics_report as er

SYNTHETIC = {
    "name": "synthetic_100MW", "turbine_rating_mw": 10.0, "turbine_count": 10, "capacity_factor": 0.4,
    "financial": {"discount_rate": 0.05, "inflation_rate": 0.02, "design_life_years": 20},
    "capex": {"turbine": 1500.0, "substructure": 1000.0, "mooring": 300.0, "array_cable": 200.0,
              "export_cable": 300.0, "installation": 500.0, "development": 200.0},
    "opex_per_kw_year": 100.0, "decomex_per_kw": 200.0,
}


def hand_values():
    """Closed-form TOTEX split of the synthetic project ($, MWh)."""
    energy = 350_400.0 * (1.0 - 1.05 ** -20) / 0.05
    capex = 4000.0 * 100_000.0
    q = 1.02 / 1.05
    opex = 10.0e6 / 1.05 * (1.0 - q ** 20) / (1.0 - q)
    decomex = 20.0e6 / 1.05 ** 20
    return energy, capex, opex, decomex


def cells(html_text, anchor):
    section = html_text.split(f'id="{anchor}"')[1].split('<div class="section"')[0]
    return re.findall(r"<td>(?:<strong>)?([^<]*)", section)


@pytest.fixture(scope="module")
def econ():
    return ec.ProjectEconomics.from_mapping(SYNTHETIC)


def test_capex_table_by_hand(econ):
    html_text = er.render_lcoe_data_sheet_html(econ, ec.compute_lcoe(econ))
    rows = cells(html_text, "capex")
    by_name = {rows[i]: (rows[i + 1], rows[i + 2]) for i in range(0, len(rows), 3)}
    for name, key in (("Turbine", "turbine"), ("Substructure", "substructure"), ("Mooring", "mooring"),
                      ("Array cable", "array_cable"), ("Export cable", "export_cable"),
                      ("Installation", "installation"), ("Development", "development")):
        per_kw = SYNTHETIC["capex"][key]
        assert by_name[name] == (f"{per_kw:,.0f}", f"{per_kw * 100_000.0 / 1e9:,.3f}")
    assert by_name["Total overnight CAPEX"] == ("4,000", "0.400")


def test_totex_table_by_hand(econ):
    energy, capex, opex, decomex = hand_values()
    assert opex == pytest.approx(146_712_000.0, rel=1e-3)
    html_text = er.render_lcoe_data_sheet_html(econ, ec.compute_lcoe(econ))
    rows = cells(html_text, "totex")
    expected = [
        "CAPEX (overnight)", f"{capex / 1e9:,.3f}", f"{capex / energy:,.1f}",
        "OPEX (discounted)", f"{opex / 1e9:,.3f}", f"{opex / energy:,.1f}",
        "DECOMEX (discounted)", f"{decomex / 1e9:,.3f}", f"{decomex / energy:,.1f}",
        "TOTEX / LCOE", f"{(capex + opex + decomex) / 1e9:,.3f}",
        f"{(capex + opex + decomex) / energy:,.1f}",
    ]
    assert rows == expected
    assert f"${(capex + opex + decomex) / energy:,.1f}/MWh" in html_text


def test_f24_result_of_another_project_is_refused(econ):
    # Before the fix the base case result rendered under the synthetic project:
    # headline $184.0/MWh against the project's own 126.9 $/MWh.
    other = ec.compute_lcoe(ec.base_case())
    with pytest.raises(ValueError, match="result does not match"):
        er.lcoe_data_sheet(econ, other)
    with pytest.raises(ValueError, match="result does not match"):
        er.render_lcoe_data_sheet_html(econ, other)
