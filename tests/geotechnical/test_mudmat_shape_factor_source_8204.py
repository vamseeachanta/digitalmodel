"""Issue #8204: the drained shape factor sq is Vesic's form, not Brinch Hansen's.

sq = 1 + (B'/L') tan(phi') is listed as Vesic's (1973) form (De Beer 1970 as
modified by Vesic 1973) by Lyamin et al., Table 1, and Qureshi et al.
(2026), Eq. 22. Both list Brinch Hansen's (1970) own form as
1 + (B'/L') sin(phi') (Qureshi et al., Eq. 36). The module keeps the tan form
and states the source of each factor in the ``_shape_factors`` docstring,
which the atlas fingerprint (ast-v2) ignores, so no atlas is rebuilt.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.geotechnical import mudmat
from digitalmodel.geotechnical.mudmat import _shape_factors, mudmat_bearing_capacity


def _drained(width, length, phi, moment=0.0):
    return mudmat_bearing_capacity(
        width_b_m=width,
        length_l_m=length,
        embedment_depth_m=1.0,
        condition="drained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=1000.0,
        friction_angle_deg=phi,
        moment_knm=moment,
    )


def test_sq_is_attributed_to_vesic_not_brinch_hansen():
    doc = " ".join((_shape_factors.__doc__ or "").split())
    assert "sq = 1 + (B'/L') tan(phi): Vesic's (1973) form" in doc
    assert "Brinch Hansen (1970) gives sq = 1 + (B'/L') sin(phi)" in doc
    assert "this module does not use that form" in doc
    module_doc = " ".join(mudmat.__doc__.split())
    assert "not Brinch Hansen's own set" in module_doc


def test_sq_hand_value_phi_32_b_over_l_two_thirds():
    # tan 32 deg = 0.624869; sq = 1 + (2/3)(0.624869) = 1.416579.
    # Brinch Hansen's sin form would give 1 + (2/3)(0.529919) = 1.353279.
    sq = _drained(2.0, 3.0, 32.0).shape_factors["sq"]
    assert sq == pytest.approx(1.416579, abs=1e-6)
    assert not math.isclose(sq, 1.353279, rel_tol=1e-3)


def test_sq_on_edges():
    # Square base, phi' = 45 deg: sq = 1 + tan 45 = 2 exactly (edge B'/L' = 1).
    assert math.isclose(_drained(2.0, 2.0, 45.0).shape_factors["sq"], 2.0, rel_tol=1e-9)
    # B built as 15 * 0.1 the way callers build it, L = B: still the square edge.
    width = 15 * 0.1
    assert math.isclose(
        _drained(width, 1.5, 45.0).shape_factors["sq"], 2.0, rel_tol=1e-9
    )
    # Eccentricity makes B' = 3 - 2 x 0.5 = 2 < L = 3; ratio uses B'/L'.
    sq = _drained(3.0, 3.0, 32.0, moment=500.0).shape_factors["sq"]
    assert sq == pytest.approx(1.416579, abs=1e-6)


def test_sq_numpy_int32_friction_angle():
    sq = _drained(2.0, 3.0, np.int32(32)).shape_factors["sq"]
    assert sq == pytest.approx(1.416579, abs=1e-6)


def _undrained(width, length):
    return mudmat_bearing_capacity(
        width_b_m=width,
        length_l_m=length,
        embedment_depth_m=0.0,
        condition="undrained",
        submerged_unit_weight_kn_m3=8.0,
        vertical_load_kn=100.0,
        undrained_shear_strength_kpa=10.0,
    )


@pytest.mark.parametrize("result", [
    pytest.param(lambda: _drained(2.0, 3.0, 32.0), id="drained"),
    pytest.param(lambda: _drained(2.0, 3.0, np.int32(32)), id="drained-int32"),
    pytest.param(lambda: _undrained(2.0, 2.0), id="undrained"),
])
def test_result_standard_names_vesic_shape_factors(result):
    # Issue #8204 item 4: the result label no longer credits the drained sq
    # and sgamma to Brinch Hansen (1970); the label is the same for every
    # condition because it describes the whole module's factor set.
    label = "DNV-RP-C212 / Brinch Hansen (1970); drained sq, sgamma: Vesic (1973)"
    assert result().standard == label
    assert mudmat.STANDARD == label
