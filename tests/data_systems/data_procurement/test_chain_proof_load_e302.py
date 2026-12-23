"""Chain proof load and link proportions by construction.

Source: DNV-OS-E302 (October 2008, amended October 2009) Ch.2 Sec.2 Table C1
(p. 22) and B202 (p. 18), checked on the page image of the held edition. The
same c-factors and proportions are published in the Ramnas Bruk Technical
Brochure, PDF p. 8 and p. 5/10,
https://ramnas.com/wp-content/uploads/2012/11/Ramnas-Technical-Broschure.pdf.
"""

import pytest

from digitalmodel.data_systems.data_procurement.mooring.database_clients.chain_db_client import (
    CHAIN_LINK_PROPORTIONS,
    ChainDatabaseClient,
    chain_mbl_kn,
    chain_proof_load_kn,
)


def test_hand_checked_r4_stud_link_76mm():
    # 0.0216 x 76^2 x (44 - 0.08 x 76) = 0.0216 x 5776 x 37.92 = 4731.0 kN
    assert chain_proof_load_kn("R4", 76, "studlink") == pytest.approx(4731.0, abs=0.5)


def test_hand_checked_r3_studless_100mm():
    # 0.0156 x 100^2 x (44 - 8) = 5616.0 kN
    assert chain_proof_load_kn("R3", 100, "studless") == pytest.approx(5616.0, abs=1e-9)


@pytest.mark.parametrize("grade, ratio", [("R3", 0.700), ("R3S", 0.723), ("R4", 0.788),
                                          ("R4S", 0.789), ("R5", 0.784)])
def test_stud_link_proof_to_break_ratio(grade, ratio):
    assert chain_proof_load_kn(grade, 120, "studlink") / chain_mbl_kn(grade, 120) == pytest.approx(ratio, abs=5e-4)


@pytest.mark.parametrize("grade, expected_kn", [
    # c x 100^2 x (44 - 8) = c x 360,000 kN, with the studless c-factor
    ("R3S", 6264.0),  # 0.0174 x 360,000
    ("R4S", 7668.0),  # 0.0213 x 360,000
    ("R5", 8028.0),   # 0.0223 x 360,000
])
def test_hand_checked_studless_100mm(grade, expected_kn):
    assert chain_proof_load_kn(grade, 100, "studless") == pytest.approx(expected_kn, abs=1e-6)


def test_studless_proof_not_above_stud_link():
    for grade in ("R3", "R3S", "R4", "R4S", "R5"):
        assert chain_proof_load_kn(grade, 100, "studless") <= chain_proof_load_kn(grade, 100, "studlink")


def test_r6_has_no_proof_load():
    with pytest.raises(ValueError):
        chain_proof_load_kn("R6", 100)
    assert ChainDatabaseClient().get_chain("R6", 100)["proof_load"] is None


def test_link_proportions():
    assert CHAIN_LINK_PROPORTIONS == {"studlink": (6.0, 3.6), "studless": (6.0, 3.35)}


def test_get_chain_applies_construction():
    client = ChainDatabaseClient()
    unspecified = client.get_chain("R4", 100)
    studless = client.get_chain("R4", 100, stud_type="studless")
    assert unspecified["proof_load"] == pytest.approx(0.0216 * 1e4 * 36)
    assert studless["proof_load"] == pytest.approx(0.0192 * 1e4 * 36)
    assert (unspecified["link_length"], unspecified["link_width"]) == (600.0, 360.0)
    assert (studless["link_length"], studless["link_width"]) == (600.0, 335.0)
    assert studless["minimum_breaking_load"] == unspecified["minimum_breaking_load"]
