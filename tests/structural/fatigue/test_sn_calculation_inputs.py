"""Hand checks with synthetic S-N curves meeting at 100 MPa and 1e6 cycles."""

import math

import numpy as np
import pandas as pd
import pytest

from digitalmodel.structural.fatigue.analysis import MultislopeSNCurve
from digitalmodel.structural.fatigue.sn_curves import (
    BilinearSNCurve,
    MeanStressCorrection,
    PowerLawSNCurve,
    StandardSNCurves,
    ThicknessCorrection,
    get_dnv_curve,
    plot_sn_curve,
)


@pytest.mark.parametrize("cycles", [1.05e6, [1.05e6, 1.1e6], np.array([1.05e6, 1.1e6])])
def test_multislope_inverse_holds_at_life_jump(cycles):
    # Synthetic hand check: 1.2e16 / 100**5 = 1.2e6 cycles at the knee.
    # Every S > 100 MPa gives 1e12 / S**3 < 1e6 cycles.
    curve = MultislopeSNCurve("gap", [3, 5], [1e12, 1.2e16], [1e6])
    stress = curve.get_stress_range(cycles)
    assert np.shape(stress) == np.shape(cycles)
    np.testing.assert_allclose(stress, 100.0, rtol=1e-12)
    assert np.all(curve.get_allowable_cycles(stress) >= cycles)


def test_multislope_inverse_checks_rounded_roots_on_both_sides():
    # 1e12 / 200**3 = 125,000 and 1.2e16 / 50**5 = 38,400,000 cycles.
    curve = MultislopeSNCurve("gap", [3, 5], [1e12, 1.2e16], [1e6])
    cycles = np.array([125_000, 1_200_000, 38_400_000])
    stress = curve.get_stress_range(cycles)
    np.testing.assert_allclose(stress, [200, 100, 50], rtol=1e-12)
    assert np.all(curve.get_allowable_cycles(stress) >= cycles)


def test_multislope_inverse_excludes_knee_when_life_drops():
    # At 100 MPa the second law allows only 62,500 cycles. Its inverse
    # at 1e6 cycles is 50 MPa. For shorter lives the first law can govern.
    curve = MultislopeSNCurve("overlap", [2, 4], [1e10, 6.25e12], [1e6])
    cycles = np.array([250_000, 1_000_000])
    stress = curve.get_stress_range(cycles)
    np.testing.assert_allclose(stress, [200, 50], rtol=1e-12)
    assert np.all(curve.get_allowable_cycles(stress) >= cycles)


@pytest.mark.parametrize("field", ["slopes", "constants", "transition_cycles", "fatigue_limit"])
@pytest.mark.parametrize("bad", [
    math.nan, math.inf, -math.inf, None, True, np.bool_(True), np.ma.masked,
    np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad",
])
def test_multislope_inverse_refuses_invalid_curve_data(field, bad):
    # A missing second law used to return the 20 MPa limit (infinite life).
    params = dict(slopes=[3, 5], constants=[1e12, 1.2e16],
                  transition_cycles=[1e6], fatigue_limit=20)
    if field == "fatigue_limit":
        params[field] = bad
    else:
        params[field][-1] = bad
    with pytest.raises(ValueError, match=field):
        MultislopeSNCurve("gap", **params).get_stress_range(1e7)


@pytest.mark.parametrize("field", ["slopes", "constants"])
def test_multislope_inverse_rechecks_edited_laws(field):
    curve = MultislopeSNCurve("gap", [3, 5], [1e12, 1.2e16], [1e6], 20)
    getattr(curve, field)[-1] = math.nan
    with pytest.raises(ValueError, match=field):
        curve.get_stress_range(1e7)


@pytest.mark.parametrize("changes", [
    dict(slopes=[], constants=[], transition_cycles=[]),
    dict(slopes=[[3], [5]]), dict(constants=[[1e12], [1.2e16]]),
    dict(slopes=[3, 0]), dict(constants=[1e12, -1]),
    dict(constants=pd.Series([pd.NA, pd.NA], dtype="Float64")),
    dict(slopes=np.ma.array([3, 5], mask=[False, True])),
    dict(transition_cycles=[0]), dict(transition_cycles=[]),
    dict(transition_cycles=[1e6, 1e5]), dict(transition_cycles=[1e6, 1e7, 1e8]),
    dict(fatigue_limit=-1), dict(name=" "), dict(material=True),
])
def test_multislope_rejects_malformed_curve(changes):
    params = dict(name="gap", slopes=[3, 5], constants=[1e12, 1.2e16],
                  transition_cycles=[1e6])
    with pytest.raises(ValueError):
        MultislopeSNCurve(**(params | changes))


def test_multislope_integer_inputs_preserve_forward_life():
    # 1.2e16 / 50**5 = 38,400,000. Negating an unsigned slope would wrap.
    curve = MultislopeSNCurve("gap", np.array([3, 5], dtype=np.uint8),
                              [1e12, 1.2e16], [np.int32(1_000_000)], np.int32(20))
    stress = curve.get_stress_range(np.int32(38_400_000))
    assert stress == pytest.approx(50)
    assert curve.get_allowable_cycles(stress) == pytest.approx(38_400_000)


def bilinear(**changes):
    params = dict(A1=1e12, m1=3, A2=1e16, m2=5, transition_cycles=1e6, fatigue_limit=10)
    return BilinearSNCurve("synthetic", **(params | changes))


@pytest.mark.parametrize("curve", [
    PowerLawSNCurve("one", 1e12, np.uint8(3)),
    PowerLawSNCurve("two", 1e12, np.uint8(3), A2=1e16, m2=np.uint8(5), knee_cycles=1e6),
    bilinear(m1=np.uint8(3), m2=np.uint8(5)),
])
def test_unsigned_slopes(curve):
    assert curve.get_allowable_cycles(200) == pytest.approx(1e12 / 200**3)
    if curve.m2 is not None:
        assert curve.get_allowable_cycles(50) == pytest.approx(1e16 / 50**5)


@pytest.mark.parametrize("changes", [
    dict(A=0), dict(m=-3), dict(m=True), dict(A="1e12"), dict(fatigue_limit=math.inf),
    dict(cutoff_cycles=-1), dict(cutoff_cycles=math.nan),
    dict(A2=1e16, m2=5, knee_cycles=0), dict(A2=1e16, m2=math.nan, knee_cycles=1e6),
])
def test_invalid_power_law(changes):
    with pytest.raises(ValueError):
        PowerLawSNCurve("invalid", **(dict(A=1e12, m=3) | changes))


@pytest.mark.parametrize("changes", [
    dict(m1=0), dict(A2=-1), dict(transition_cycles=0), dict(fatigue_limit=True),
])
def test_invalid_bilinear(changes):
    with pytest.raises(ValueError):
        bilinear(**changes)


@pytest.mark.parametrize("count", [None, math.nan, True, "1000", 0, -1, -math.inf,
                                   [], np.array([1e6, 0]), [1e6, None]])
def test_bilinear_inverse_refuses_invalid_counts(count):
    with pytest.raises(ValueError, match="cycles"):
        bilinear().get_stress_range(count)


def test_inverse_arrays():
    # 1e12/100**3 = 1e6, 1e16/50**5 = 32e6, infinite life at the 10 MPa limit.
    assert bilinear().get_stress_range([1e6, 32e6, math.inf]) == pytest.approx([100, 50, 10])
    with pytest.raises(ValueError, match="cycles"):
        PowerLawSNCurve("empty", 1e12, 3).get_stress_range([])


@pytest.mark.parametrize("method,args", [
    ("goodman", (100, 100, math.inf)), ("soderberg", (-100, 100, 250)),
    ("gerber", (True, 0, 400)), ("walker", (100, math.nan, 400)),
    ("walker", (100, 50, None)), ("walker", (100, 50, 400, True)),
])
def test_invalid_correction_inputs(method, args):
    with pytest.raises(ValueError):
        getattr(MeanStressCorrection, method)(*args)


@pytest.mark.parametrize("mean", [-400, -500])
def test_gerber_has_no_finite_amplitude_outside_parabola(mean):
    # 1 - (mean / 400)**2 <= 0 at either end of the parabola.
    assert MeanStressCorrection.gerber(100, mean, 400) == math.inf
    assert MeanStressCorrection.gerber(100, -100, 400) == pytest.approx(100 / 0.9375)


@pytest.mark.parametrize("amplitude,mean", [(0, 100), (1e-15, 100), (np.uint8(100), np.uint8(200))])
def test_walker_half_exponent(amplitude, mean):
    # At gamma = 1/2 the expression reduces to sqrt(Sa * Smax).
    expected = math.sqrt(float(amplitude) * (float(amplitude) + float(mean)))
    assert MeanStressCorrection.walker(amplitude, mean, 400) == pytest.approx(expected, rel=1e-13, abs=0)


@pytest.mark.parametrize("amplitude", [0, 1e-6, np.int32(0), 50])
def test_walker_zero_exponent_returns_maximum_stress(amplitude):
    # At gamma = 0, Smax ** 1 * Sa ** 0 = Smax = Sa + 100 MPa, also as Sa -> 0+.
    result = MeanStressCorrection.walker(amplitude, 100, 400, gamma=0)
    assert result == pytest.approx(float(amplitude) + 100, rel=1e-15, abs=0)


@pytest.mark.parametrize("gamma", [-0.1, 1.5, math.nan, math.inf, None, np.bool_(True),
                                   np.timedelta64(1, "s"), 1j, "0.5"])
def test_walker_exponent_outside_zero_to_one_is_refused(gamma):
    with pytest.raises(ValueError, match="gamma"):
        MeanStressCorrection.walker(0, 100, 400, gamma=gamma)


def test_thickness_inputs():
    with pytest.raises(ValueError, match="thickness"):
        get_dnv_curve("D", thickness=True)
    apply = ThicknessCorrection.apply_thickness_effect
    base = PowerLawSNCurve("synthetic", 1e12, 3)
    with pytest.raises(ValueError, match="exponent"):
        apply(base, 50, 25, False)
    with pytest.raises(ValueError, match="base_curve"):
        apply(None, 50)
    assert apply(base, 50, 25, 0.25).get_allowable_cycles(100) == pytest.approx(1e6 / 2**0.75)


@pytest.mark.parametrize("bounds,count", [((0, 1e6), 3), ((math.nan, 1e6), 3),
                                           ((), 3), ((1e6, 32e6), 0), ((1e6, 32e6), True)])
def test_plot_requires_valid_cycle_grid(bounds, count):
    with pytest.raises(ValueError):
        plot_sn_curve(bilinear(), bounds, count)


def test_curve_selection_requires_names():
    with pytest.raises(ValueError, match="curve_class"):
        StandardSNCurves.get_dnv_c203_curve(None)
    with pytest.raises(ValueError, match="environment"):
        StandardSNCurves.get_dnv_c203_curve("D", None)
    with pytest.raises(ValueError, match="standard"):
        StandardSNCurves.get_multislope_curve(None, "D_MULTISLOPE")
    with pytest.raises(ValueError, match="curve_class"):
        StandardSNCurves.get_curve("DNV", [])
    # DNV-RP-C203 (2011), Table 2-1, D in air, upper branch.
    assert StandardSNCurves.get_dnv_c203_curve("D").get_allowable_cycles(100) == pytest.approx(
        10**12.164 / 100**3
    )


def test_plot_requires_a_curve_and_boolean_spacing():
    with pytest.raises(ValueError, match="curve"):
        plot_sn_curve(None)
    curve = PowerLawSNCurve("synthetic", 1e12, 3)
    with pytest.raises(ValueError, match="log_scale"):
        plot_sn_curve(curve, (1e3, 1e5), 3, log_scale="False")
    cycles, stress = plot_sn_curve(curve, (1e3, 1e5), 3, log_scale=False)
    assert cycles[1] == 50500
    assert stress[1] == pytest.approx((1e12 / 50500)**(1 / 3))
