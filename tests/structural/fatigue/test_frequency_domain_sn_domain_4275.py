"""Issue #4275 items 5 and 11: spectral methods outside their qualified S-N domain.

Comparators are hand calculations, not production output:

- Rayleigh narrow-band range moment, Metals 11 (2021), 1333, Eq. (5) in range
  form, as transcribed in tests/fatigue/test_benasciutti_tovo.py:60-70:
  D = nu0 * (2*sqrt(2*m0))**m * Gamma(1 + m/2) / A.
- BT2 is qualified for a single-slope curve without an endurance limit
  (docs/domains/fatigue/benasciutti-tovo-correction.md, "Qualification and limits").
"""

import math

import numpy as np
import pytest

from digitalmodel.structural.fatigue.frequency_domain import (
    DirlikMethod,
    NarrowBandMethod,
    SingleMomentMethod,
    TovoBenasciuttiMethod,
    compare_frequency_methods,
)
from digitalmodel.structural.fatigue.sn_curves import BilinearSNCurve, PowerLawSNCurve

# Unit-area triangle at 1 Hz: m0 = 1 and nu0 = 1 per second.
LINE = ([0.0, 1.0, 2.0], [0.0, 1.0, 0.0])


@pytest.fixture
def rectangle():
    # docs/domains/fatigue/benasciutti-tovo-correction.md, worked example.
    hz = np.linspace(1, 5, 16385) * math.sqrt(3 / 31) / (2 * math.pi)
    return hz, np.full_like(hz, 1 / (hz[-1] - hz[0]))


OUTSIDE_BT2 = {
    # PowerLawSNCurve defaults to cutoff_cycles=1e7 (a finite life cap).
    "default_cycle_cap": lambda: PowerLawSNCurve("capped", A=1.0, m=3.0),
    "fatigue_limit": lambda: PowerLawSNCurve(
        "limit", A=1.0, m=3.0, fatigue_limit=0.1, cutoff_cycles=math.inf),
    "bilinear": lambda: BilinearSNCurve(
        "bilinear", A1=1.0, m1=3.0, A2=1.0, m2=5.0, transition_cycles=1.0),
}


@pytest.mark.parametrize("make_curve", OUTSIDE_BT2.values(), ids=OUTSIDE_BT2.keys())
def test_bt_rejects_curves_outside_bt2_domain(rectangle, make_curve):
    """On main the default capped curve returned 1.273240/s for the rectangle.

    The BT2 value for the same spectrum and slope is 4.240310/s
    (tests/fatigue/test_benasciutti_tovo.py:60-70), and the cap at 1e7 cycles
    can only add damage, so 1.273240/s understated damage by a factor of 3.33.
    """
    with pytest.raises(ValueError, match="BT2"):
        TovoBenasciuttiMethod().calculate_damage_rate(*rectangle, make_curve())


def test_bt_still_returns_bt2_for_unrestricted_power_law(rectangle):
    curve = PowerLawSNCurve("unrestricted", A=1.0, m=3.0, cutoff_cycles=math.inf)
    result = TovoBenasciuttiMethod().calculate_damage_rate(*rectangle, curve)
    assert result.damage_rate == pytest.approx(4.240309903003382, rel=1e-6)


def test_single_moment_capped_curve_where_cap_does_not_bind():
    """A=1, m=3, cap 1e7: the cap binds only below 1e-7**(1/3) = 0.004642.

    The Rayleigh range probability below that range is
    1 - exp(-0.004642**2/8) = 2.7e-6, so its extra damage is below
    2.7e-6 * 1e-7 per second. Hand value: (2*sqrt(2))**3 * Gamma(2.5) = 30.079539.
    """
    curve = PowerLawSNCurve("capped", A=1.0, m=3.0)
    result = SingleMomentMethod().calculate_damage_rate(*LINE, curve)
    expected = (2 * math.sqrt(2)) ** 3 * math.gamma(2.5)
    assert result.damage_rate == pytest.approx(expected, rel=1e-9)
    assert result.expected_cycles_per_second == pytest.approx(1.0)


def test_single_moment_capped_curve_where_cap_governs():
    """A=1e12, m=3, cap 1e7: N = 1e7 for every range below 46.4 (unit variance).

    The Rayleigh probability above 46.4 is exp(-46.4**2/8) < 1e-116, so every
    cycle at one per second consumes 1e-7: hand value 1e-7 per second.
    """
    curve = PowerLawSNCurve("capped", A=1e12, m=3.0)
    result = SingleMomentMethod().calculate_damage_rate(*LINE, curve)
    assert result.damage_rate == pytest.approx(1e-7, rel=1e-9)
    reproduced = result.expected_cycles_per_second / curve.get_allowable_cycles(
        result.equivalent_stress)
    assert reproduced == pytest.approx(result.damage_rate, rel=1e-9)


def test_single_moment_agrees_with_narrow_band_for_capped_curve(rectangle):
    # Both use m0 and m2 only with a Rayleigh range density.
    curve = PowerLawSNCurve("capped", A=1.0, m=3.0)
    single = SingleMomentMethod().calculate_damage_rate(*rectangle, curve)
    narrow = NarrowBandMethod().calculate_damage_rate(*rectangle, curve)
    assert single.damage_rate == pytest.approx(narrow.damage_rate, rel=1e-12)


def test_comparison_with_capped_curve_records_only_bt2(rectangle):
    curve = PowerLawSNCurve("capped", A=1.0, m=3.0)
    table = compare_frequency_methods(*rectangle, curve)
    assert set(table["method"]) == {"Narrow-band", "Dirlik", "Single-Moment"}
    assert set(table.attrs["errors"]) == {"Tovo-Benasciutti"}
    dirlik = DirlikMethod().calculate_damage_rate(*rectangle, curve)
    assert dirlik.damage_rate == pytest.approx(4.3274607691640465, rel=1e-6)
