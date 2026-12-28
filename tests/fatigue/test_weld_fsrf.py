"""Weld fatigue strength reduction factor applied once (#5621)."""

from __future__ import annotations

import math
from dataclasses import replace

import pytest

from digitalmodel.fatigue.sn_library import SNCurveRecord
from digitalmodel.fatigue.weld_fsrf import (
    WeldFactorInputError,
    WeldQuality,
    weld_fatigue_life,
)
from examples.calculix.nozzle_figures import DOCS, table

# A single-slope test curve, m = 3.5, log10(a) = 13.60 (stress range, MPa).
# Its constants are test inputs, not a claim about any published curve.
CURVE = SNCurveRecord(
    curve_id="TEST:smooth-bar:m3.5", standard="test", curve_class="smooth-bar",
    m1=3.5, log_a1=13.60, n_transition=None, endurance_limit=None,
)
QUALITY = WeldQuality("full penetration butt", "as-welded", "ultrasonic", 100)
BASIS = "assumed sensitivity case, public issue #5621"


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


@pytest.mark.parametrize("field", ["weld_type", "surface_condition", "inspection_method"])
@pytest.mark.parametrize("bad", ["", "  ", "unknown", "Unknown", None, True, math.nan, "other"])
def test_quality_inputs_are_required(field, bad):
    with pytest.raises(WeldFactorInputError, match=field):
        replace(QUALITY, **{field: bad})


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


def test_method_alone_cannot_imply_full_coverage():
    with pytest.raises(TypeError, match="inspection_extent_percent"):
        WeldQuality("fillet", "as-welded", "visual")


@pytest.mark.parametrize("bad", [None, True, math.nan, "NaN", "unknown", "TBD"])
def test_factor_requires_a_stated_basis(bad):
    with pytest.raises(WeldFactorInputError, match="factor_basis"):
        _life(100, 2, False, basis=bad)


@pytest.mark.parametrize("bad", [None, True, False, "50", math.nan, math.inf, -math.inf])
@pytest.mark.parametrize("field", ["stress_range_mpa", "factor", "inspection_extent_percent"])
def test_refuse_invalid_numbers(field, bad):
    with pytest.raises(WeldFactorInputError, match=field):
        if field == "inspection_extent_percent":
            replace(QUALITY, inspection_extent_percent=bad)
        else:
            args = {"stress_range_mpa": 100, "factor": 2, field: bad}
            _life(args["stress_range_mpa"], args["factor"], notch=False)


@pytest.mark.parametrize("extent", [-1, 0, 100.001, 10**400])
def test_coverage_domain(extent):
    with pytest.raises(WeldFactorInputError, match="inspection_extent_percent"):
        replace(QUALITY, inspection_extent_percent=extent)


@pytest.mark.parametrize("bad", [None, True, "visual", math.nan])
def test_refuse_invalid_quality_or_curve(bad):
    with pytest.raises(WeldFactorInputError, match="quality"):
        _life(100, 2, False, quality=bad)
    with pytest.raises(WeldFactorInputError, match="curve"):
        _life(100, 2, False, curve=bad)


def test_renamed_welded_curve_cannot_carry_a_second_notch():
    from digitalmodel.fatigue.sn_library import get_library_curve

    renamed = get_library_curve("DNV-RP-C203:D:air").model_copy(update={"curve_id": "local:D"})
    with pytest.raises(WeldFactorInputError, match="smooth-bar"):
        _life(100, 2, False, curve=renamed)


@pytest.mark.parametrize("stress, factor", [(0, 2), (1e308, 2), (1e200, 1), (1e-200, 1)])
def test_unrepresentable_life_is_refused(stress, factor):
    with pytest.raises(WeldFactorInputError):
        _life(stress, factor, False)


@pytest.mark.parametrize("update", [
    {"curve_id": " "}, {"m1": -1}, {"log_a1": math.nan},
    {"m2": 3}, {"log_a2": 13}, {"m2": 3, "log_a2": 13},
    # A discontinuous fit gives a longer life after crossing 150 MPa.
    {"m2": 3, "log_a2": 9, "endurance_limit": 150},
])
def test_bad_curve_cannot_increase_life(update):
    with pytest.raises(WeldFactorInputError, match="curve"):
        _life(100, 2, False, curve=CURVE.model_copy(update=update))


def test_two_slopes_use_the_actual_cycle_ratio():
    # Assumed continuous fit at 100 MPa. At 50 MPa N = 10^14 / 50^4
    # and at 200 MPa N = 10^12 / 200^3. A single K^m would be wrong.
    curve = CURVE.model_copy(update={
        "m1": 3, "log_a1": 12, "m2": 4, "log_a2": 14, "endurance_limit": 100,
    })
    result = _life(50, 4, False, curve=curve)
    assert result.allowable_cycles_without_factor == pytest.approx(16_000_000)
    assert result.allowable_cycles == pytest.approx(125_000)
    assert result.life_reduction == pytest.approx(128)


def test_inspection_alone_never_changes_the_supplied_factor():
    partial = replace(QUALITY, inspection_method="radiographic", inspection_extent_percent=12.5)
    result = _life(100, 2, False, quality=partial)
    assert result.allowable_cycles == _life(100, 2, False).allowable_cycles
    assert result.factor == 2
    assert result.to_dict()["inspection_method"] == "radiographic"
    assert result.to_dict()["inspection_extent_percent"] == 12.5
    assert "assumed" in result.quality_level_status
    assert "not established" in result.quality_level_status


@pytest.mark.parametrize("extent, k, effective, cycles, ratio", [
    (10, 2.0, 386.8060, 8_785.65, 11.3),
    (100, 1.2, 232.0836, 52_510.29, 1.9),
])
def test_nozzle_sheet(extent, k, effective, cycles, ratio):
    # Public nozzle study (#5628), junction M+B at 0.3125 mm spacing.
    # Zero load to 2 MPa. The range excludes the weld notch.
    saved = (DOCS / "calculix-nozzle-vessel.md").read_text(encoding="utf-8")
    [stress] = [r["M+B"] for r in table(saved, "M+B") if r["h (mm)"] == 0.3125]
    assert stress == 193.403
    # Assumed N = 10^13 / (S^3 sqrt(S)), N0 = 99,398.26.
    # Public #5621 reports K^3.5 rounded to one decimal. No table lookup.
    curve = CURVE.model_copy(update={"curve_id": "assumed:nozzle", "log_a1": 13.0})
    quality = WeldQuality("full penetration groove", "as-welded", "ultrasonic", extent)
    r = _life(stress, k, False, curve=curve, quality=quality)
    assert r.factor_applied_times == 1
    assert r.effective_stress_range_mpa == pytest.approx(effective, abs=1e-9)
    assert r.allowable_cycles_without_factor == pytest.approx(99_398.26, abs=0.005)
    assert r.allowable_cycles == pytest.approx(cycles, abs=0.005)
    assert round(r.life_reduction, 1) == ratio
    sheet = (DOCS.parent / "fatigue/calc-nozzle-weld.md").read_text(encoding="utf-8")
    row = (
        f"| {r.inspection_extent_percent:g}% | {r.factor:.1f} | "
        f"{r.effective_stress_range_mpa:.4f} | {r.allowable_cycles:,.2f} | "
        f"{r.life_reduction:.1f} |"
    )
    assert row in sheet
