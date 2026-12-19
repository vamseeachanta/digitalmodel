# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""DNV 2.7-3 (May 2011) Sec. 7.3.2 sling MBL on the sling-load reference case.

Reference case of the llm-wiki page "Sling Loads, Skew and Dynamic Factors":
20 t gross mass lifted offshore on four matched legs at 45 degrees from vertical,
centred CoG, g = 9.80665 m/s2.

Hand calculation, class R45:
    DF  = 1.4 + 0.6 sqrt(50 / 20)                 = 2.34868   (Table 3-4)
    F   = DF x 20 t x 9.80665                     = 460.66 kN (3.5.1)
    RSF = 1.2 x 1.25 x 0.25 x F / cos 45 deg      = 244.30 kN (3.5.4)
    MBL = 2.0 x RSF                               = 488.6 kN  (7.3.2)
The page gives 422.8 kN (R30), 488.6 kN (R45) and 554.4 kN (R60).
"""

import math

import pytest

from digitalmodel.lifting_lug.code_checks import (
    dnv_273_load_factors, dnv_273_sling_required_mbl_kn,
)

G_PAGE_M_S2 = 9.80665
MASS_T = 20.0


def _rsf_kn(operational_class: str) -> float:
    factors = dnv_273_load_factors(MASS_T, operational_class, legs=4, skew_factor=1.25,
                                   most_loaded_share=0.25, sling_angle_deg=45.0)
    return math.prod(f.value for f in factors) * MASS_T * G_PAGE_M_S2


def test_reference_case_r45_by_hand():
    design = 1.4 + 0.6 * math.sqrt(50.0 / MASS_T)
    rsf_hand = 1.2 * 1.25 * 0.25 * design * MASS_T * G_PAGE_M_S2 / math.cos(math.radians(45.0))
    assert rsf_hand == pytest.approx(244.30, abs=0.01)
    assert _rsf_kn("R45") == pytest.approx(rsf_hand)
    result = dnv_273_sling_required_mbl_kn(_rsf_kn("R45"), edition="2011-05")
    assert result["required_mbl_kN"] == pytest.approx(2.0 * rsf_hand)
    assert result["required_mbl_kN"] == pytest.approx(488.6, abs=0.05)
    assert result["clause"] == "DNV 2.7-3 (2011-05) 7.3.2"
    assert result["factor_on_rsf"] == 2.0


@pytest.mark.parametrize("operational_class, page_mbl_kn", [
    ("R30", 422.8), ("R45", 488.6), ("R60", 554.4),
])
def test_page_rows(operational_class, page_mbl_kn):
    result = dnv_273_sling_required_mbl_kn(_rsf_kn(operational_class), edition="2011-05")
    assert result["required_mbl_kN"] == pytest.approx(page_mbl_kn, abs=0.05)


def test_ratio_to_api_rp_2a_wsd_end():
    # The other end of the row: API RP 2A-WSD 2.4.2.f, 4 x 196.133 / (4 cos 45) = 277.4 kN.
    api_kn = 4.0 * MASS_T * G_PAGE_M_S2 / (4.0 * math.cos(math.radians(45.0)))
    dnv_kn = dnv_273_sling_required_mbl_kn(_rsf_kn("R45"), edition="2011-05")["required_mbl_kN"]
    assert api_kn == pytest.approx(277.4, abs=0.05)
    assert dnv_kn / api_kn == pytest.approx(1.76, abs=0.005)


@pytest.mark.parametrize("edition", [None, "", "2011", "2013-06", "DNVGL-ST-E273"])
def test_edition_is_required(edition):
    with pytest.raises(ValueError, match="no edition is assumed"):
        dnv_273_sling_required_mbl_kn(244.3, edition=edition)


@pytest.mark.parametrize("rsf", [0.0, -1.0, math.nan, math.inf, True])
def test_rsf_must_be_positive(rsf):
    with pytest.raises(ValueError, match="resultant_sling_force_kN"):
        dnv_273_sling_required_mbl_kn(rsf, edition="2011-05")
