"""Wire rope strength and EA from the repository's table; chain EA is a
stiffness (#5434, PRO-118)."""

import pytest

from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade,
    ChainProperties,
    LinkType,
    WireRopeProperties,
)


def test_wire_rope_values_are_the_table_row():
    # aqwa/wire.csv 6x36ws_iwrc 64 mm: MBL 2860 kN, EA 122247.692 kN, 16.2 kg/m.
    # The former formula gave 1770 x 64^2 / 1000 = 7249.9 kN and EA 8e7 "kN".
    wire = WireRopeProperties.from_excel_formula(64.0)
    assert wire.mbl == pytest.approx(2860.0)
    assert wire.stiffness == pytest.approx(122247.692)
    assert wire.weight_air == pytest.approx(16.2)
    assert "estimate" in wire.source


def test_wire_rope_without_a_table_row_is_refused():
    # 76 mm: the formula without a breaking-force factor read 10,224 kN.
    with pytest.raises(ValueError, match="breaking-force factor"):
        WireRopeProperties.from_excel_formula(76.0)


@pytest.mark.parametrize(
    "link, expected_kn",
    # 85.4 / 101.0 d^2 kN (#4363): 120 mm gives 1,229,760 / 1,454,400 kN; the
    # former 54.4e6 / 64e6 were moduli.
    [(LinkType.STUDLESS, 1229760.0), (LinkType.STUD_LINK, 1454400.0)],
)
def test_chain_ea_is_a_stiffness(link, expected_kn):
    chain = ChainProperties.from_excel_formula(120, ChainGrade.R4, link)
    assert chain.stiffness == pytest.approx(expected_kn)
