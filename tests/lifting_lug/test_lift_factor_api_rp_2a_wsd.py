# # Copyright (c) 2024 Digital Model Project
# # Licensed under the MIT License. See LICENSE file for details.

"""API RP 2A-WSD 2.4.2.c lift load factors on the lift-dynamic-factor reference case.

Reference case of row 10 of code variation report CV-2026-001 r2: one 50 t static hook
load lifted offshore in air, one lift point in pure tension.

Hand calculation:
    lift point factor, open sea     = 2.0         (2.4.2.c, dynamic effect included)
    basic tension allowable         = 0.6 Fy      (2.4.2.d, 3.2.1; no one-third increase)
    yield needed / static stress    = 2.0 / 0.6 = 3.33
The report row gives 3.33 for API RP 2A-WSD and 2.22 for ISO 19902 (ratio 1.50).
"""

import pytest

from digitalmodel.lifting_lug.code_checks import api_rp_2a_wsd_lift_load_factor

EDITION = "21st edition, Supplement 3 (2007)"


def test_reference_case():
    result = api_rp_2a_wsd_lift_load_factor("offshore", "lift_point", edition=EDITION)
    assert result["load_factor"] == 2.0
    assert result["required_yield_over_static_tension_stress"] == pytest.approx(2.0 / 0.6)
    assert round(result["required_yield_over_static_tension_stress"], 2) == 3.33
    assert "2.4.2.c" in result["clause"] and "2007" in result["clause"]
    # The other end of the row (ISO 19902, second-hand, not coded): 2.22 in the report row.
    assert result["required_yield_over_static_tension_stress"] / 2.22 == pytest.approx(1.50, abs=0.005)


@pytest.mark.parametrize("location, member, factor", [
    ("offshore", "lift_point", 2.0), ("offshore", "other", 1.35),
    ("sheltered", "lift_point", 1.5), ("sheltered", "other", 1.15),
    ("land", "lift_point", 1.0), ("land", "other", 1.0),
])
def test_factor_table(location, member, factor):
    for edition in ("21st edition, Supplement 2 (2005)", EDITION):
        result = api_rp_2a_wsd_lift_load_factor(location, member, edition=edition)
        assert result["load_factor"] == factor
        assert result["required_yield_over_static_tension_stress"] == pytest.approx(factor / 0.6)


@pytest.mark.parametrize("edition", [None, "", "2007", "22nd edition (2014)"])
def test_edition_is_required(edition):
    with pytest.raises(ValueError, match="no edition is assumed"):
        api_rp_2a_wsd_lift_load_factor("offshore", "lift_point", edition=edition)


@pytest.mark.parametrize("location, member, message", [
    ("open sea", "lift_point", "lift_location"), ("offshore", "padeye", "member"),
])
def test_inputs_are_named(location, member, message):
    with pytest.raises(ValueError, match=message):
        api_rp_2a_wsd_lift_load_factor(location, member, edition=EDITION)
