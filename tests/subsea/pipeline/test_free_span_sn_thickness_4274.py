"""Free-span S-N thickness effect (#4274 item 30).

Hand calculation, DNV-RP-C203 (October 2011) section 2.4.3, Eq. (2.4.3):
S_eff = S * (t / t_ref)**k, t_ref = 25 mm (section 2.4.1). The F-class values
log a1 = 11.455, m1 = 3 (Table 2-2, seawater with CP) and k = 0.25 are taken
from the repository transcription in ``digitalmodel.fatigue.c203_sn_tables``.

S = 100 MPa, t = 50 mm, f = 1 Hz:
    S_eff = 100 * 2**0.25            = 118.921 MPa
    N     = 10**11.455 / S_eff**3    = 1.695e5 cycles (< 1e6 knee)
    D     = 3.15576e7 / N            = 186.156 per year
Without the thickness effect, N = 10**11.455 / 1e6 and D = 110.689 per year.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.subsea.pipeline.free_span.models import (
    EnvironmentType,
    PipeSpanInput,
)
from digitalmodel.subsea.pipeline.free_span.span_fatigue_damage import (
    SpanFatigueDamage,
)

_YEAR_S = 3.15576e7


def _hand_damage(stress_mpa: float, thickness_mm: float | None) -> float:
    factor = 1.0 if thickness_mm is None else max(1.0, thickness_mm / 25.0) ** 0.25
    allowable = 10 ** 11.455 / (stress_mpa * factor) ** 3
    return _YEAR_S / allowable


def _inp(**kwargs) -> PipeSpanInput:
    return PipeSpanInput(
        od_m=0.2731, wt_m=0.0127, span_length_m=34.0,
        sn_curve_class="F", environment=EnvironmentType.SEAWATER_CP, **kwargs,
    )


def test_hand_values():
    assert _hand_damage(100.0, 50.0) == pytest.approx(186.156, rel=1e-5)
    assert _hand_damage(100.0, None) == pytest.approx(110.689, rel=1e-5)


def test_detail_thickness_above_reference_increases_damage():
    damage = SpanFatigueDamage(_inp(sn_detail_thickness_mm=50.0), 1.0, 100.0)
    assert damage.damage_per_year() == pytest.approx(_hand_damage(100.0, 50.0), rel=1e-9)
    assert damage.thickness_factor == pytest.approx(2 ** 0.25, rel=1e-12)


def test_detail_thickness_at_or_below_reference_has_no_effect():
    # Section 2.4.3 applies the factor only for t > t_ref.
    for thickness in (12.7, 25.0):
        damage = SpanFatigueDamage(_inp(sn_detail_thickness_mm=thickness), 1.0, 100.0)
        assert damage.damage_per_year() == pytest.approx(_hand_damage(100.0, None), rel=1e-9)
        assert damage.thickness_factor == 1.0


def test_omitted_detail_thickness_is_reported_as_not_applied():
    damage = SpanFatigueDamage(_inp(), 1.0, 100.0)
    assert damage.damage_per_year() == pytest.approx(_hand_damage(100.0, None), rel=1e-9)
    assert damage.thickness_factor == 1.0
    assert damage.thickness_correction_applied is False


def test_explicit_exponent_overrides_class_value():
    # The exponent depends on the detail (e.g. tubular butt welds made from one
    # side), so it is an input; 0.10 here only exercises the override path.
    damage = SpanFatigueDamage(
        _inp(sn_detail_thickness_mm=50.0, sn_thickness_exponent=0.10), 1.0, 100.0,
    )
    expected = _YEAR_S / (10 ** 11.455 / (100.0 * 2 ** 0.10) ** 3)
    assert damage.damage_per_year() == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("bad", [0.0, -5.0, math.nan, math.inf, True])
def test_invalid_detail_thickness_rejected(bad):
    with pytest.raises(ValueError, match="sn_detail_thickness_mm"):
        SpanFatigueDamage(_inp(sn_detail_thickness_mm=bad), 1.0, 100.0)


@pytest.mark.parametrize("bad", [-0.1, math.nan, math.inf])
def test_invalid_exponent_rejected(bad):
    with pytest.raises(ValueError, match="sn_thickness_exponent"):
        SpanFatigueDamage(
            _inp(sn_detail_thickness_mm=50.0, sn_thickness_exponent=bad), 1.0, 100.0,
        )
