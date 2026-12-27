"""Weld fatigue strength reduction factor applied once (#5621)."""

from __future__ import annotations

import math

import pytest

from digitalmodel.fatigue.sn_library import SNCurveRecord
from digitalmodel.fatigue.weld_fsrf import (
    WeldFactorInputError,
    WeldQuality,
    weld_fatigue_life,
)

# A single-slope test curve, m = 3.5, log10(a) = 13.60 (stress range, MPa).
# Its constants are test inputs, not a claim about any published curve.
CURVE = SNCurveRecord(
    curve_id="TEST:smooth-bar:m3.5", standard="test", curve_class="smooth-bar",
    m1=3.5, log_a1=13.60, n_transition=None, endurance_limit=None,
)
QUALITY = WeldQuality("full penetration butt", "as-welded", "volumetric, full extent")
BASIS = "user copy: edition, table and page stated in the project basis"


def _life(stress, factor, notch, curve=CURVE, quality=QUALITY, basis=BASIS):
    return weld_fatigue_life(stress, curve, quality=quality, factor=factor,
                             factor_basis=basis, stress_includes_weld_notch=notch)


def test_factor_applied_once_on_structural_stress_hand_value():
    # S = 100 MPa: N0 = 10**13.6 / 100**3.5 = 10**6.6 = 3,981,072 cycles.
    # K = 2.0: N = 10**13.6 / 200**3.5 = 10**(13.6 - 3.5 * 2.301030) = 10**5.546395
    #        = 3,981,072 / 11.31371 = 351,880 cycles; N0 / N = 2**3.5.
    r = _life(100.0, 2.0, notch=False)
    assert r.factor_applied_times == 1
    assert r.effective_stress_range_mpa == pytest.approx(200.0)
    assert r.allowable_cycles_without_factor == pytest.approx(10 ** 6.6, rel=1e-12)
    assert r.allowable_cycles == pytest.approx(351_880, rel=1e-5)
    assert r.life_reduction == pytest.approx(2 ** 3.5, rel=1e-12)


def test_factor_not_applied_twice_when_stress_holds_the_notch():
    # A peak stress that already contains the weld notch: K is not applied.
    r = _life(200.0, 2.0, notch=True)
    assert r.factor_applied_times == 0
    assert r.effective_stress_range_mpa == pytest.approx(200.0)
    assert r.life_reduction == pytest.approx(1.0)
    # Same life as the structural stress with K applied once: no double count.
    assert r.allowable_cycles == pytest.approx(_life(100.0, 2.0, notch=False).allowable_cycles)


@pytest.mark.parametrize("k, ratio", [(1.2, 1.2 ** 3.5), (2.5, 2.5 ** 3.5), (4.0, 128.0)])
def test_life_ratio_is_k_to_the_m(k, ratio):
    # The table in #5621: 1.2 -> 1.9, 2.5 -> 24.7, 4.0 -> 128.
    assert _life(100.0, k, notch=False).life_reduction == pytest.approx(ratio, rel=1e-12)


@pytest.mark.parametrize("field", ["weld_type", "surface_condition", "inspection"])
@pytest.mark.parametrize("bad", ["", "  ", "unknown", "Unknown", None])
def test_quality_inputs_are_required(field, bad):
    values = {"weld_type": "fillet", "surface_condition": "as-welded", "inspection": "visual"}
    values[field] = bad
    with pytest.raises(WeldFactorInputError, match=field):
        WeldQuality(**values)


def test_factor_and_basis_and_notch_statement_are_required():
    with pytest.raises(WeldFactorInputError, match="at least 1.0"):
        _life(100.0, 0.9, notch=False)
    with pytest.raises(WeldFactorInputError, match="at least 1.0"):
        _life(100.0, math.nan, notch=False)
    with pytest.raises(WeldFactorInputError, match="factor_basis"):
        _life(100.0, 2.0, notch=False, basis="")
    with pytest.raises(WeldFactorInputError, match="stated as True or False"):
        _life(100.0, 2.0, notch=None)
    with pytest.raises(WeldFactorInputError, match="positive"):
        _life(-5.0, 2.0, notch=False)


def test_boolean_stress_or_factor_is_refused():
    # bool is an int subclass: True read as 1 MPa or as a factor of 1.0.
    with pytest.raises(WeldFactorInputError, match="stress_range_mpa"):
        _life(True, 2.0, notch=False)
    with pytest.raises(WeldFactorInputError, match="factor"):
        _life(100.0, True, notch=False)


def test_unchecked_asme_library_curves_are_refused():
    with pytest.raises(WeldFactorInputError, match="not yet checked"):
        _life(100.0, 2.0, notch=False, curve="ASME-VIII:Ferritic-110:air")


def test_result_states_that_quality_level_is_not_derived():
    d = _life(100.0, 2.0, notch=False).to_dict()
    assert "not established" in d["quality_level_status"]
    assert d["weld_type"] == "full penetration butt"
    assert d["factor_basis"] == BASIS


@pytest.mark.parametrize("curve_id", ["DNV-RP-C203:D:air", "BS7608:F:air", "JIS-B8266:A:air"])
@pytest.mark.parametrize("as_record", [False, True])
def test_library_design_curves_are_refused(curve_id, as_record):
    # A welded-joint curve already holds the weld notch: K on top of class D
    # (m = 3) would divide life by 2**3 = 8 a second time. No library curve is
    # recorded as a Division 2 smooth-bar curve, so none may carry the factor.
    from digitalmodel.fatigue.sn_library import get_library_curve

    curve = get_library_curve(curve_id) if as_record else curve_id
    with pytest.raises(WeldFactorInputError, match="smooth-bar"):
        _life(100.0, 2.0, notch=False, curve=curve)


def test_unknown_curve_id_string_is_refused():
    with pytest.raises(WeldFactorInputError, match="SNCurveRecord"):
        _life(100.0, 2.0, notch=False, curve="TEST:smooth-bar:m3.5")


@pytest.mark.parametrize("field,bad", [("m1", -3), ("m1", math.nan), ("m2", math.inf)])
def test_smooth_bar_slopes(field, bad):
    curve = CURVE.model_copy(update={"m1": 3, "log_a1": 12})
    with pytest.raises(WeldFactorInputError, match=field):
        _life(100, 2, False, curve.model_copy(update={field: bad}))
    assert _life(100, 2, False, curve).allowable_cycles == pytest.approx(125000)
