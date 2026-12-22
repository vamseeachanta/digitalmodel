"""Chain mass per metre from published data (#4363).

Coefficients: Orcina OrcaFlex help, "Chain" and "Chain: Mechanical properties"
(21.9 d^2 stud link, 19.9 d^2 studless, te/m with d in m, from Scana Ramnas
catalogue data). Table rows: Ramnas Bruk Technical Brochure, p. 8 (weight kg/m,
stud / studless), https://ramnas.com/wp-content/uploads/2012/11/Ramnas-Technical-Broschure.pdf.
"""

import pytest

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    CHAIN_MASS_COEFFICIENTS,
    CHAIN_SUBMERGED_FACTOR,
    ChainDatabaseClient,
    chain_mass_kg_per_m,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade,
    ChainProperties,
    LinkType,
)

# Ramnas p. 8: diameter (mm) -> (stud link, studless) kg/m.
RAMNAS_P8 = {76: (126, 116), 100: (219, 200), 120: (315, 288), 152: (506, 462)}
LINK = {"studlink": LinkType.STUD_LINK, "studless": LinkType.STUDLESS}


def test_orcina_coefficients():
    assert CHAIN_MASS_COEFFICIENTS == {"studlink": 0.0219, "studless": 0.0199}


@pytest.mark.parametrize("diameter", sorted(RAMNAS_P8))
@pytest.mark.parametrize("index, stud_type", [(0, "studlink"), (1, "studless")])
def test_mass_matches_ramnas_table(diameter, index, stud_type):
    published = RAMNAS_P8[diameter][index]
    assert chain_mass_kg_per_m(diameter, stud_type) == pytest.approx(published, rel=0.01)


@pytest.mark.parametrize("stud_type", ["studlink", "studless"])
@pytest.mark.parametrize("diameter", [76, 120])
def test_both_code_paths_agree(diameter, stud_type):
    formula = ChainProperties.from_excel_formula(diameter, ChainGrade.R4, LINK[stud_type])
    record = ChainDatabaseClient().get_chain("R4", diameter, stud_type=stud_type)
    assert formula.weight_air == pytest.approx(record["mass_per_meter"], abs=0.005)
    assert formula.weight_water == pytest.approx(record["submerged_mass_per_meter"], abs=0.005)
    assert formula.weight_water == pytest.approx(formula.weight_air * CHAIN_SUBMERGED_FACTOR)


def test_studless_is_lighter_than_stud_link():
    # Ramnas studless page: "a saving of some 9% in weight" against stud link.
    ratio = chain_mass_kg_per_m(100, "studless") / chain_mass_kg_per_m(100, "studlink")
    assert ratio == pytest.approx(0.909, abs=0.005)


def test_unspecified_record_keeps_stud_link_mass():
    record = ChainDatabaseClient().get_chain("R4", 76)
    assert record["stud_type"] == "unspecified"
    assert record["mass_per_meter"] == round(0.0219 * 76**2, 2)


@pytest.mark.parametrize("stud_type", ["", "welded", None])
def test_unknown_stud_type_rejected(stud_type):
    with pytest.raises(ValueError, match="stud type"):
        chain_mass_kg_per_m(76, stud_type)


@pytest.mark.parametrize("diameter", [0, -1, float("nan"), float("inf")])
def test_invalid_diameter_rejected(diameter):
    with pytest.raises(ValueError, match="diameter"):
        chain_mass_kg_per_m(diameter, "studless")
