# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""F3 of the wind_propulsion module report (#7994): the ITTC locator of the
1/9 wind-profile exponent, read in ITTC 7.5-04-01-01.1 Revision 06 (2021),
Annex E, E.2, Eq. (E-8), page 38 of 77."""
from digitalmodel.wind_propulsion.aero import ALPHA_CIRC896
from digitalmodel.wind_propulsion.sources import REFERENCES


def test_ittc_profile_exponent_locator_is_confirmed():
    ref = REFERENCES["height_power_law_exponent_ittc"]
    assert ref.status == "confirmed"
    assert "7.5-04-01-01.1" in ref.document and "Revision 06" in ref.document
    assert ref.locator == "Annex E, E.2, Eq. (E-8), page 38 of 77"
    # Eq. (E-8): V_WTref = V_WT (Z_ref / Z_a)^(1/9)
    assert ALPHA_CIRC896 == 1.0 / 9.0


def test_circ896_entry_no_longer_defers_the_ittc_clause():
    ref = REFERENCES["height_power_law_alpha_1_9_cap_300m"]
    assert "to verify" not in ref.note
    assert "2017 edition" in ref.note and "not read" in ref.note
