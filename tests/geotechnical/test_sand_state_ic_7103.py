"""Review finding F22 of the CPT sand correlations (#7103).

F22: ``sand_state`` gated Dr = sqrt(Qtn/350) on ``point.ic >= 1.6``. A NaN Ic
compares False, so an EVALUATED ``NormalisedCPT`` with Qtn 100 and an unknown
Ic returned Dr = 0.535 as EVALUATED, outside the Ic < 1.6 condition of the
cited equation (G22 p. 49). A non-finite Ic is now refused with ValueError,
as a non-finite Qtn already was.

Synthetic inputs: one corrected row (qc 1000 kPa, fs 20 kPa, u2 200 kPa,
area ratio 0.8, total stress 90 kPa, pore pressure 50 kPa at 5 m).
"""
from __future__ import annotations

import dataclasses
import math

import pytest

from digitalmodel.geotechnical import cpt

_CONDITIONS = cpt.SandConditions(True, True, True, True, True, True, True)


def _point(**changes):
    data = cpt.CPTData([5.0], [1000.0], [20.0], area_ratio=0.8,
                       pressure_unit="kPa", u2=[200.0])
    row = cpt.correct_cpt(data, total_stress_pa=[90000.0],
                          equilibrium_pore_pressure_pa=[50000.0])[0]
    point = cpt.normalise_cpt([row], method="2009")[0]
    return dataclasses.replace(point, **changes)


def test_clean_sand_point_matches_hand_values():
    # Qtn 100, Ic 1.5: Dr = sqrt(100/350) = 0.534522; phi = 17.6 + 11 x 2 = 39.6 deg.
    state = cpt.sand_state(_point(qtn=100.0, ic=1.5), conditions=_CONDITIONS)
    assert state.relative_density.status == cpt.EVALUATED
    assert state.relative_density.value == pytest.approx(math.sqrt(100.0 / 350.0), rel=1e-15)
    assert state.friction_angle.value == pytest.approx(39.6, rel=1e-15)


def test_ic_at_bound_is_not_evaluated():
    state = cpt.sand_state(_point(qtn=100.0, ic=1.6), conditions=_CONDITIONS)
    assert state.relative_density.status == cpt.NOT_EVALUATED


@pytest.mark.parametrize("ic", [math.nan, math.inf, -math.inf])
def test_non_finite_ic_is_refused_not_evaluated(ic):
    """F22: a NaN Ic returned Dr = 0.535 as EVALUATED."""
    with pytest.raises(ValueError, match="Ic"):
        cpt.sand_state(_point(qtn=100.0, ic=ic), conditions=_CONDITIONS)


def test_non_finite_qtn_is_still_refused():
    with pytest.raises(ValueError, match="Qtn"):
        cpt.sand_state(_point(qtn=math.nan, ic=1.5), conditions=_CONDITIONS)
