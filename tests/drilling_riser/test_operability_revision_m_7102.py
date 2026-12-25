"""Revision M of the drilling riser module report: ``operability`` (#7102).

Hand values on synthetic inputs, and the F28 and F29 refusals. F28: the scatter
entries of ``operability_fraction`` were not checked, so a NaN Hs counted as a
non-operable sea state, a negative or boolean Hs as an operable one, and inf was
accepted. F29: finite inputs whose result left the float range returned inf.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser import operability as op


def test_hand_values():
    # Hs_limit = allowable / RAO: 2.0 / 0.8 = 2.5 m.
    assert op.significant_wave_height_limit(0.8, 2.0) == pytest.approx(2.5, rel=1e-15)
    # 3 of the 5 sea states are at or below 2.5 m (2.5 itself counts).
    assert op.operability_fraction([1.0, 2.0, 2.5, 3.0, 4.0], 2.5) == pytest.approx(0.6, rel=1e-15)
    # 5 % of 1,500 m = 75 m.
    assert op.watch_circle_radius_m(5.0, 1500.0) == pytest.approx(75.0, rel=1e-15)


@pytest.mark.parametrize("scatter", [[1.0, math.nan, 3.0], [1.0, -2.0, 3.0],
                                     [1.0, math.inf], [1.0, True]])
def test_f28_bad_scatter_entry_is_refused(scatter):
    with pytest.raises(ValueError, match="hs_scatter"):
        op.operability_fraction(scatter, 2.5)


def test_f29_result_overflow_is_refused():
    with pytest.raises(ValueError, match="significant wave height limit"):
        op.significant_wave_height_limit(1e-320, 1e10)
    with pytest.raises(ValueError, match="watch circle radius"):
        op.watch_circle_radius_m(1e308, 1e308)


@pytest.mark.parametrize("scatter", [[], ()])
def test_f30_empty_scatter_is_refused(scatter):
    # F30 (revision N): no sea state is evidence for nothing, so the fraction is
    # not established; 0.0 read as never operable.
    with pytest.raises(ValueError, match="hs_scatter must hold at least one sea state"):
        op.operability_fraction(scatter, 3.0)
