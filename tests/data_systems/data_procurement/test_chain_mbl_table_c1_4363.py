"""Chain break load (MBL) against published table rows (#4363).

Source: DNV-OS-E302 (October 2008, amended October 2009) Ch.2 Sec.2 Table C1,
break load c-factors R3 0.0223, R3S 0.0249, R4 0.0274, R4S 0.0304, R5 0.0320,
the same for stud link and studless chain. The kN rows below are copied from
the Ramnas Bruk Technical Brochure, PDF p. 8, "Proof and break loads (kN)",
https://ramnas.com/wp-content/uploads/2012/11/Ramnas-Technical-Broschure.pdf.
"""

import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    ChainDatabaseClient,
    chain_mbl_kn,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade, ChainProperties, LinkType,
)

# Ramnas brochure p. 8, break load (kN), rows 76, 100 and 120 mm.
PUBLISHED_BREAK_KN = {
    76: {"R3": 4884, "R3S": 5454, "R4": 6001, "R4S": 6658, "R5": 7009},
    100: {"R3": 8028, "R3S": 8964, "R4": 9864, "R4S": 10944, "R5": 11520},
    120: {"R3": 11047, "R3S": 12334, "R4": 13573, "R4S": 15059, "R5": 15852},
}
ROWS = [(d, g, kn) for d, row in PUBLISHED_BREAK_KN.items() for g, kn in row.items()]


@pytest.mark.parametrize("diameter, grade, published_kn", ROWS)
def test_mbl_matches_published_row(diameter, grade, published_kn):
    # The table rounds to whole kN.
    assert chain_mbl_kn(grade, diameter) == pytest.approx(published_kn, abs=0.5)


@pytest.mark.parametrize("link", [LinkType.STUD_LINK, LinkType.STUDLESS])
def test_formula_chain_mbl_is_the_same_for_both_constructions(link):
    chain = ChainProperties.from_excel_formula(120, ChainGrade.R4, link)
    assert chain.mbl == pytest.approx(13573, abs=0.5)


def test_strength_basis_cites_table_c1():
    record = ChainDatabaseClient().get_chain("R4", 120)
    assert record["strength_basis"].startswith("DNV-OS-E302 (Oct 2008) Ch.2 Sec.2 Table C1")
    assert "break load" in record["strength_basis"]


@pytest.mark.parametrize("diameter", [np.int32(76), np.float32(76.0), np.array(76)])
def test_numpy_diameters_accepted(diameter):
    assert chain_mbl_kn("R4", diameter) == pytest.approx(6001.31, abs=0.01)


@pytest.mark.parametrize("diameter", [True, np.bool_(True), None, "76", 76 + 0j,
                                      np.ma.masked, math.nan, math.inf, 0, -76])
def test_mbl_refuses_non_real_or_non_positive_diameter(diameter):
    with pytest.raises((TypeError, ValueError)):
        chain_mbl_kn("R4", diameter)


@pytest.mark.parametrize("diameter", [True, "120", None, math.nan])
def test_formula_chain_refuses_bad_diameter(diameter):
    with pytest.raises((TypeError, ValueError)):
        ChainProperties.from_excel_formula(diameter, ChainGrade.R4, LinkType.STUDLESS)


@pytest.mark.parametrize("diameter", [1e-200, 550, 551, 1e140, 1e308])
def test_break_load_must_remain_positive_and_finite(diameter):
    # 44 - 0.08 d reaches zero at 550 mm. Tiny d can underflow on squaring.
    with pytest.raises(ValueError):
        chain_mbl_kn("R4", diameter)
    with pytest.raises(ValueError):
        ChainProperties.from_excel_formula(diameter, ChainGrade.R4, LinkType.STUDLESS)


@pytest.mark.parametrize("diameter", [True, np.array([76]), 1e-200, 1e308])
def test_unrated_grade_still_requires_a_valid_diameter(diameter):
    with pytest.raises((TypeError, ValueError)):
        ChainDatabaseClient()._generate_chain_spec("R6", diameter)


def test_formula_chain_rejects_mass_underflow():
    # The mass coefficient is smaller than the R4 breaking-load coefficient.
    with pytest.raises(ValueError, match="mass"):
        ChainProperties.from_excel_formula(1e-161, ChainGrade.R4, LinkType.STUDLESS)


@pytest.mark.parametrize("diameter", [Decimal("76"), Fraction(76), np.int32(76),
                                      np.float32(76.0), np.array(76), 76])
def test_formula_chain_accepts_real_scalar_diameters(diameter):
    # R4 76 mm: 0.0274 x 76^2 x (44 - 0.08 x 76) = 0.0274 x 5776 x 37.92 = 6001.310208 kN.
    # Studless EA 85.4 x 5776 = 493270.4 kN.
    chain = ChainProperties.from_excel_formula(diameter, ChainGrade.R4, LinkType.STUDLESS)
    assert type(chain.diameter) is float and chain.diameter == 76.0
    assert chain.mbl == pytest.approx(6001.310208, rel=1e-12)
    assert chain.stiffness == pytest.approx(493270.4, rel=1e-12)
