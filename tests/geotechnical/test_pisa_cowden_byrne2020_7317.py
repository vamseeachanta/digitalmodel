# ABOUTME: Pins the Cowden till PISA calibration to Byrne et al. (2020) Table 4, second stage (#7317).
# ABOUTME: Values re-read first-hand from Geotechnique 70(11), p. 1040 (open access, CC-BY).
import pytest

from digitalmodel.geotechnical import pisa_py
from digitalmodel.geotechnical.pisa_py import (
    COWDEN_CLAY, COWDEN_CLAY_HB, COWDEN_CLAY_MB, COWDEN_CLAY_MT)

# Byrne et al. (2020), Table 4, "Second-stage calibration" column, p. 1040.
TABLE_4_SECOND_STAGE = {
    "p": (COWDEN_CLAY, {"v_pu": 241.4, "k_p1": 10.60, "k_p2": -1.650, "n_p1": 0.9390,
                        "n_p2": -0.03345, "p_u1": 10.70, "p_u2": -7.101,
                        "p_u_decay": -0.3085}),
    "m": (COWDEN_CLAY_MT, {"k_m1": 1.420, "k_m2": -0.09643, "n_m1": 0.0, "n_m2": 0.0,
                           "m_u1": 0.2899, "m_u2": -0.04775}),
    "HB": (COWDEN_CLAY_HB, {"v_hu1": 235.7, "v_hu2": 0.0, "k_h1": 2.717, "k_h2": -0.3575,
                            "n_h1": 0.8793, "n_h2": -0.03150, "h_u1": 0.4038,
                            "h_u2": 0.04812}),
    "MB": (COWDEN_CLAY_MB, {"psi_u": 173.1, "k_m1": 0.2146, "k_m2": -0.002132,
                            "n_m1": 1.079, "n_m2": -0.1087, "m_u1": 0.8192,
                            "m_u2": -0.08588}),
}


@pytest.mark.parametrize("component", sorted(TABLE_4_SECOND_STAGE))
def test_cowden_calibration_matches_byrne_2020_table_4(component):
    held, table = TABLE_4_SECOND_STAGE[component]
    assert held == pytest.approx(table, rel=0, abs=0)


def test_cowden_calibration_source_is_recorded_first_hand():
    source = pisa_py.CALIBRATION_SOURCES["cowden_clay"]
    assert "Byrne" in source and "Table 4" in source and "p. 1040" in source
    assert "10.1680/jgeot.18.P.255" in source
