"""Chain EA depends on construction (#4363).

Orcina, OrcaFlex help "Chain" (reference [M7] of
docs/research/mooring-industry-practice.md): EA = 0.854e8 d^2 kN studless and
1.01e8 d^2 kN stud link, d in m. Hand values at 76 mm (0.076 m):
studless 0.854e8 x 0.005776 = 493,270.4 kN; stud link 1.01e8 x 0.005776 = 583,376 kN.
"""

import pytest

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    ChainDatabaseClient,
    chain_ea_kn,
)
from digitalmodel.marine_ops.marine_engineering.mooring_analysis.component_database import (
    ChainGrade,
    ChainProperties,
    LinkType,
)


def test_ea_by_construction_matches_hand_values():
    assert chain_ea_kn(76, "studless") == pytest.approx(493270.4)
    assert chain_ea_kn(76, "studlink") == pytest.approx(583376.0)


@pytest.mark.parametrize("bad", [0, -76, float("nan"), float("inf")])
def test_ea_refuses_bad_diameter(bad):
    with pytest.raises(ValueError):
        chain_ea_kn(bad, "studlink")


def test_ea_refuses_unknown_construction():
    with pytest.raises(ValueError, match="stud type"):
        chain_ea_kn(76, "unspecified")


def test_chain_properties_ea_differs_by_link_type():
    studless = ChainProperties.from_excel_formula(76, ChainGrade.R3, LinkType.STUDLESS)
    studlink = ChainProperties.from_excel_formula(76, ChainGrade.R3, LinkType.STUD_LINK)
    assert studless.stiffness == pytest.approx(493270.4)
    assert studlink.stiffness == pytest.approx(583376.0)


def test_client_applies_named_construction_and_keeps_unspecified():
    client = ChainDatabaseClient()
    unspecified = client.get_chain("R4", 76)
    assert unspecified["stud_type"] == "unspecified"
    assert unspecified["axial_stiffness_ea"] == pytest.approx(493270.0)
    assert client.get_chain("R4", 76, stud_type="studlink")["axial_stiffness_ea"] == pytest.approx(583376.0)
    assert client.get_chain("R4", 76, stud_type="studless")["axial_stiffness_ea"] == pytest.approx(493270.0)
