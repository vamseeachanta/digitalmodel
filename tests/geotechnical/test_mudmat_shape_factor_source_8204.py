"""Issues #8204 and #8217: the source of each drained shape factor.

sq = 1 + (B'/L') tan(phi') is Vesic's (1973) form (Lyamin et al. 2007,
Table 1; Qureshi et al. 2026, Eq. 22). Brinch Hansen's (1970) own sq is
1 + (B'/L') sin(phi') (Lyamin Table 1; Qureshi Eqs. 21 and 36). sc and sgamma
are the same in Brinch Hansen (1970) and Vesic (1973) (Lyamin Table 1;
Qureshi Eqs. 19/20, 24/25 and 37/38), so only sq differs. Neither source says
the tan form descends from De Beer (1970) through Vesic, so the module does not
say so (after-merge read of #8217).
"""

from __future__ import annotations

import datetime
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


def _doc(obj):
    return " ".join((obj.__doc__ or "").split())


def test_sq_is_attributed_to_vesic_not_brinch_hansen():
    doc = _doc(_shape_factors)
    assert "sq = 1 + (B'/L') tan(phi): Vesic's (1973) form" in doc
    assert "Brinch Hansen (1970) gives sq = 1 + (B'/L') sin(phi)" in doc
    assert "this module does not use that form" in doc


def test_sc_and_sgamma_are_shared_by_brinch_hansen_and_vesic():
    # Lyamin Table 1 gives sgamma = 1 - 0.4 B/L >= 0.6 in both the
    # Brinch-Hansen (1970) and Vesic (1973) rows; Qureshi Eqs. 19/20 and
    # 24/25 give the same sc and sgamma for both authors.
    doc = _doc(_shape_factors)
    assert (
        "sgamma = 1 - 0.4 B'/L': Brinch Hansen (1970) and Vesic (1973) alike"
        in doc
    )
    assert "sc = 1 + (B'/L') Nq/Nc: Brinch Hansen (1970) and Vesic (1973) alike" in doc
    module_doc = _doc(mudmat)
    assert (
        "sc and sgamma are the same in Brinch Hansen (1970) and Vesic (1973); "
        "only sq differs" in module_doc
    )
    assert "not Brinch Hansen's own set" not in module_doc


def test_no_unsourced_de_beer_lineage():
    # Neither cited source says "De Beer (1970) as modified by Vesic (1973)".
    for text in (_doc(mudmat), _doc(_shape_factors), __doc__ or ""):
        assert "modified by Vesic" not in " ".join(text.split())


def test_sq_hand_value_phi_32_b_over_l_two_thirds():
    # tan 32 deg = 0.62486935; sq = 1 + (2/3)(0.62486935) = 1.4165796.
    # Brinch Hansen's sin form would give 1 + (2/3)(0.52991926) = 1.3532795.
    sq = _drained(2.0, 3.0, 32.0).shape_factors["sq"]
    assert sq == pytest.approx(1.4165796, abs=1e-7)
    assert not math.isclose(sq, 1.3532795, rel_tol=1e-3)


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
    assert sq == pytest.approx(1.4165796, abs=1e-7)


def test_sq_numpy_int32_friction_angle():
    sq = _drained(2.0, 3.0, np.int32(32)).shape_factors["sq"]
    assert sq == pytest.approx(1.4165796, abs=1e-7)
    # Called directly with NumPy integers, too.
    shape = _shape_factors(np.int64(32), np.int32(2), np.int64(3), 30.0, 20.0)
    assert shape["sq"] == pytest.approx(1.4165796, abs=1e-7)
    # sgamma = 1 - 0.4 (2/3) = 0.7333333; sc = 1 + (2/3)(20/30) = 1.4444444.
    assert shape["sgamma"] == pytest.approx(0.7333333, abs=1e-7)
    assert shape["sc"] == pytest.approx(1.4444444, abs=1e-7)


def test_sgamma_floor_on_square_edge():
    # B'/L' = 1: sgamma = 1 - 0.4 = 0.6, exactly the Hansen/Vesic floor.
    shape = _shape_factors(45.0, 2.0, 2.0, 10.0, 10.0)
    assert math.isclose(shape["sgamma"], 0.6, rel_tol=1e-12)


_GOOD = {"phi_deg": 32.0, "b_eff": 2.0, "l_eff": 3.0, "nc": 30.0, "nq": 20.0}
_BAD = [
    True,
    np.bool_(False),
    float("nan"),
    float("inf"),
    None,
    1 + 0j,
    "32",
    "3x",
    np.timedelta64(3, "s"),
    np.datetime64("2026-01-01"),
    datetime.timedelta(seconds=3),
    datetime.datetime(2026, 1, 1),
    np.ma.masked,
    np.ma.masked_array(3.0, mask=True),
]


@pytest.mark.parametrize("name", sorted(_GOOD))
@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_shape_factors_refuse_non_real_inputs(name, bad):
    kwargs = dict(_GOOD, **{name: bad})
    with pytest.raises(ValueError, match=name):
        _shape_factors(**kwargs)


@pytest.mark.parametrize(
    "kwargs",
    [
        {"phi_deg": -1.0},
        {"phi_deg": 90.0},
        {"b_eff": 0.0},
        {"l_eff": -3.0},
        {"nc": 0.0},
        {"nq": -1.0},
        {"b_eff": 4.0},  # B' > L'
    ],
    ids=repr,
)
def test_shape_factors_refuse_out_of_domain(kwargs):
    with pytest.raises(ValueError):
        _shape_factors(**dict(_GOOD, **kwargs))
