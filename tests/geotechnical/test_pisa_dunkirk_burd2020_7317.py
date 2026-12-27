# ABOUTME: Pins the General Dunkirk Sand Model (GDSM) PISA calibration to Burd et al. (2020) Table 6 (#7317).
# ABOUTME: Values re-read first-hand from Geotechnique 70(11), p. 1060 (open access, CC-BY).
import pytest

from digitalmodel.geotechnical import pisa_py
from digitalmodel.geotechnical.pisa_py import (
    DUNKIRK_SAND, DUNKIRK_SAND_HB, DUNKIRK_SAND_MB, DUNKIRK_SAND_MT)

# Burd et al. (2020), Table 6, "Relative density functions for the GDSM", p. 1060.
# A pair "<name>_0", "<name>_dr" is "<name>_0 + <name>_dr * D_R", D_R a decimal.
# k_m2 (m) and k_m2 (M_B) are zero: Table 5 gives k_m and k_M with no depth or
# L/D term.
TABLE_6 = {
    "p": (DUNKIRK_SAND, {"v_pu_0": 146.1, "v_pu_dr": -92.11, "k_p1_0": 8.731,
                         "k_p1_dr": -0.6982, "k_p2": -0.9178, "n_p_0": 0.917,
                         "n_p_dr": 0.06193, "p_u1_0": 0.3667, "p_u1_dr": 25.89,
                         "p_u2_0": 0.3375, "p_u2_dr": -8.900}),
    "m": (DUNKIRK_SAND_MT, {"k_m1": 17.00, "k_m2": 0.0, "n_m": 0.0, "m_u1": 0.2605,
                            "m_u2_0": -0.1989, "m_u2_dr": 0.2019}),
    "HB": (DUNKIRK_SAND_HB, {"v_hu1_0": 0.5150, "v_hu1_dr": 2.883, "v_hu2_0": 0.1695,
                             "v_hu2_dr": -0.7018, "k_h1_0": 6.505, "k_h1_dr": -2.985,
                             "k_h2_0": -0.007969, "k_h2_dr": -0.4299, "n_h1_0": 0.09978,
                             "n_h1_dr": 0.7974, "n_h2_0": 0.004994, "n_h2_dr": -0.07005,
                             "h_u1_0": 0.09952, "h_u1_dr": 0.7996, "h_u2_0": 0.03988,
                             "h_u2_dr": -0.1606}),
    "MB": (DUNKIRK_SAND_MB, {"psi_u": 44.89, "k_m1": 0.3515, "k_m2": 0.0, "n_m_0": 0.300,
                             "n_m_dr": 0.4986, "m_u1_0": 0.09981, "m_u1_dr": 0.3710,
                             "m_u2_0": 0.01998, "m_u2_dr": -0.09041}),
}


@pytest.mark.parametrize("component", sorted(TABLE_6))
def test_dunkirk_calibration_matches_burd_2020_table_6(component):
    held, table = TABLE_6[component]
    assert held == pytest.approx(table, rel=0, abs=0)


def test_dunkirk_calibration_source_is_recorded_first_hand():
    source = pisa_py.CALIBRATION_SOURCES["dunkirk_sand"]
    assert "Burd" in source and "Table 6" in source and "p. 1060" in source
    assert "10.1680/jgeot.18.P.277" in source
    assert "45%" in source and "90%" in source
