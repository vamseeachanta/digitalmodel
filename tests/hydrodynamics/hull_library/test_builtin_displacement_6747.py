"""Built-in hull displacements follow a stated block coefficient (#6747).

Delta = Cb * rho_sw * L * B * T, with rho_sw = 1.025 t/m^3. Hand values:
BOX-50: 1.00 * 1.025 * 50 * 12 * 2 = 1230 t; FST-100: 0.85 * 1.025 * 100 * 18 * 5.5
= 8625.375 t; LNGC-300: 0.75 * 1.025 * 300 * 50 * 13 = 149906.25 t.
"""

import pytest

from digitalmodel.hydrodynamics.hull_library.lookup import (
    _BUILTIN_HULLS,
    HullLookup,
    HullLookupTarget,
)

_BY_ID = {h["hull_id"]: h for h in _BUILTIN_HULLS}

HAND_DISPLACEMENT_T = {
    "BOX-50": 1230.0,
    "FST-100": 8625.375,
    "FST-150": 22870.3125,
    "LNGC-250": 95036.71875,
    "LNGC-300": 149906.25,
    "FPSO-260": 145882.1,
    "FPSO-320": 301104.0,
}


@pytest.mark.parametrize("hull_id, expected", sorted(HAND_DISPLACEMENT_T.items()))
def test_builtin_displacement_matches_hand_value(hull_id, expected):
    assert _BY_ID[hull_id]["displacement_t"] == pytest.approx(expected, rel=1e-12)


@pytest.mark.parametrize("hull_id", sorted(HAND_DISPLACEMENT_T))
def test_builtin_block_coefficient_is_stated_and_physical(hull_id):
    h = _BY_ID[hull_id]
    cb = h["displacement_t"] / (1.025 * h["loa_m"] * h["beam_m"] * h["draft_m"])
    assert cb == pytest.approx(h["block_coefficient"], rel=1e-12)
    assert 0.5 <= cb <= 1.0


def test_box_hull_is_a_full_box():
    assert _BY_ID["BOX-50"]["block_coefficient"] == 1.0


def test_semi_submersible_has_no_box_displacement():
    """L x B x T of a semi encloses open water, so no Cb-based value is given."""
    assert _BY_ID["SEMI-100"]["displacement_t"] is None
    match = HullLookup().get_hull_form(
        HullLookupTarget(loa_m=100.0, beam_m=80.0, draft_m=22.0, displacement_t=40000.0)
    )
    assert match.hull_id == "SEMI-100"
    assert match.displacement_ratio is None


def test_displacement_ratio_against_builtin_uses_stated_cb():
    """A target with the FST-100 dimensions at Cb 0.85 has ratio 1."""
    match = HullLookup().get_hull_form(
        HullLookupTarget(loa_m=100.0, beam_m=18.0, draft_m=5.5, displacement_t=8625.375)
    )
    assert match.hull_id == "FST-100"
    assert match.displacement_ratio == pytest.approx(1.0, rel=1e-12)
