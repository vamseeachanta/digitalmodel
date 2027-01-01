# ABOUTME: Tests for stranded_barrels — recovery-gap aggregate as a low/high range (#894).
"""Tests for digitalmodel.field_development.stranded_barrels."""

from __future__ import annotations

import datetime as dt
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.field_development.stranded_barrels import (
    FieldRecovery,
    aggregate_stranded_barrels,
    load_field_recoveries,
)

# Synthetic fields only; no real field data.
A = FieldRecovery("A", ooip_mmbbl=1000.0, observed_recovery=0.05,
                  analog_recovery_low=0.10, analog_recovery_high=0.20)
B = FieldRecovery("B", ooip_mmbbl=500.0, observed_recovery=0.08,
                  analog_recovery_low=0.10, analog_recovery_high=0.30,
                  deferred_mmbbl=4.0)


def test_range_worked_by_hand():
    # A: (0.10-0.05)*1000 = 50, (0.20-0.05)*1000 = 150
    # B: (0.10-0.08)*500 = 10,  (0.30-0.08)*500 = 110
    r = aggregate_stranded_barrels([A, B], price_low_usd_per_bbl=40.0,
                                   price_high_usd_per_bbl=80.0)
    assert r.stranded_low_mmbbl == pytest.approx(60.0)
    assert r.stranded_high_mmbbl == pytest.approx(260.0)
    assert r.deferred_mmbbl == pytest.approx(4.0)
    # 60 MMbbl * $40 = $2.4 B; 260 MMbbl * $80 = $20.8 B
    assert r.value_low_busd == pytest.approx(2.4)
    assert r.value_high_busd == pytest.approx(20.8)
    assert r.per_field["B"] == pytest.approx((10.0, 110.0))


def test_observed_above_analog_strands_nothing():
    f = FieldRecovery("C", 100.0, 0.25, 0.10, 0.20)
    r = aggregate_stranded_barrels([f], 50.0, 50.0)
    assert (r.stranded_low_mmbbl, r.stranded_high_mmbbl) == (0.0, 0.0)


def test_numpy_scalars_accepted():
    f = FieldRecovery("D", np.int32(200), np.float64(0.05), np.float32(0.1), 0.2)
    r = aggregate_stranded_barrels([f], np.int32(40), np.int64(60))
    assert r.stranded_low_mmbbl == pytest.approx(10.0, rel=1e-6)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, np.bool_(True),
                                 "1.0", 1 + 0j, dt.timedelta(1), dt.datetime(2026, 1, 1),
                                 np.ma.masked])
@pytest.mark.parametrize("field", ["ooip_mmbbl", "observed_recovery",
                                   "analog_recovery_low", "analog_recovery_high",
                                   "deferred_mmbbl"])
def test_field_inputs_refuse_non_real(field, bad):
    kwargs = dict(name="X", ooip_mmbbl=100.0, observed_recovery=0.05,
                  analog_recovery_low=0.1, analog_recovery_high=0.2)
    kwargs[field] = bad
    with pytest.raises((TypeError, ValueError)):
        FieldRecovery(**kwargs)


@pytest.mark.parametrize("bad", [float("nan"), None, True, "40", -1.0])
def test_prices_refuse_bad_values(bad):
    with pytest.raises((TypeError, ValueError)):
        aggregate_stranded_barrels([A], bad, 80.0)
    with pytest.raises((TypeError, ValueError)):
        aggregate_stranded_barrels([A], 40.0, bad)


@pytest.mark.parametrize("kwargs", [
    dict(ooip_mmbbl=0.0), dict(observed_recovery=1.2), dict(analog_recovery_low=-0.1),
    dict(analog_recovery_low=0.3, analog_recovery_high=0.2), dict(deferred_mmbbl=-1.0),
    dict(name=""), dict(name=None),
])
def test_field_domain(kwargs):
    base = dict(name="X", ooip_mmbbl=100.0, observed_recovery=0.05,
                analog_recovery_low=0.1, analog_recovery_high=0.2)
    base.update(kwargs)
    with pytest.raises((TypeError, ValueError)):
        FieldRecovery(**base)


def test_aggregate_refuses_bad_sets():
    with pytest.raises(ValueError):
        aggregate_stranded_barrels([], 40.0, 80.0)
    with pytest.raises(ValueError):
        aggregate_stranded_barrels([A, A], 40.0, 80.0)
    with pytest.raises(ValueError):
        aggregate_stranded_barrels([A], 80.0, 40.0)
    with pytest.raises(TypeError):
        aggregate_stranded_barrels([{"name": "A"}], 40.0, 80.0)


def test_load_from_yaml(tmp_path):
    p = tmp_path / "in.yml"
    p.write_text(
        "fields:\n"
        "  - {name: A, ooip_mmbbl: 1000, observed_recovery: 0.05,\n"
        "     analog_recovery_low: 0.10, analog_recovery_high: 0.20}\n"
    )
    fields = load_field_recoveries(p)
    assert fields == [A]


def test_load_refuses_missing_column(tmp_path):
    p = tmp_path / "in.yml"
    p.write_text("fields:\n  - {name: A, ooip_mmbbl: 1000, observed_recovery: 0.05}\n")
    with pytest.raises(ValueError, match="analog_recovery_low"):
        load_field_recoveries(p)
    p.write_text("other: 1\n")
    with pytest.raises(ValueError, match="fields"):
        load_field_recoveries(p)


# --- reconciliation against a basin resource range (#894) ---------------------

def test_reconcile_share_worked_by_hand():
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    r = aggregate_stranded_barrels([A, B], 40.0, 80.0)  # 60 to 260 MMbbl
    # Synthetic resource range 3000 to 15000 MMboe.
    c = reconcile_with_resource(r, resource_low_mmboe=3000.0, resource_high_mmboe=15000.0)
    # Smallest share: 60 / 15000 = 0.004; largest: 260 / 3000 = 0.08667
    assert c.share_low == pytest.approx(0.004)
    assert c.share_high == pytest.approx(260.0 / 3000.0)
    assert c.exceeds_resource is False


def test_reconcile_flags_aggregate_above_resource():
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    r = aggregate_stranded_barrels([A, B], 40.0, 80.0)  # high 260 MMbbl
    c = reconcile_with_resource(r, resource_low_mmboe=200.0, resource_high_mmboe=1000.0)
    assert c.share_high == pytest.approx(1.3)
    assert c.exceeds_resource is True


@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), float("inf"), None, True,
                                 np.bool_(True), "3000", 1 + 0j, dt.timedelta(1),
                                 dt.datetime(2026, 1, 1), np.ma.masked])
@pytest.mark.parametrize("arg", ["resource_low_mmboe", "resource_high_mmboe"])
def test_reconcile_refuses_bad_resource(arg, bad):
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    r = aggregate_stranded_barrels([A], 40.0, 80.0)
    kwargs = dict(resource_low_mmboe=3000.0, resource_high_mmboe=15000.0)
    kwargs[arg] = bad
    with pytest.raises((TypeError, ValueError)):
        reconcile_with_resource(r, **kwargs)


def test_reconcile_numpy_ints_and_order():
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    r = aggregate_stranded_barrels([A], 40.0, 80.0)  # 50 to 150 MMbbl
    c = reconcile_with_resource(r, np.int32(3000), np.int64(15000))
    assert c.share_high == pytest.approx(0.05)
    with pytest.raises(ValueError):
        reconcile_with_resource(r, 15000.0, 3000.0)
    with pytest.raises(TypeError):
        reconcile_with_resource({"stranded_low_mmbbl": 1.0}, 3000.0, 15000.0)


# --- YAML 1.1 base-60 and octal forms are text, not numbers (#7015 follow-up) --

_ROW = ("fields:\n"
        "  - {{name: A, ooip_mmbbl: {ooip}, observed_recovery: 0.05,\n"
        "     analog_recovery_low: 0.10, analog_recovery_high: 0.20,\n"
        "     deferred_mmbbl: {deferred}}}\n")


@pytest.mark.parametrize("ooip, deferred", [
    ("1:30", "0"),        # YAML 1.1 base 60: 1*60 + 30 = 90
    ("1000", "12:30:00"),  # 12*3600 + 30*60 + 0 = 45000
    ("010", "0"),         # YAML 1.1 octal: 1*8 + 0 = 8
    ("0x10", "0"),        # hexadecimal: 16
    ("0b101", "0"),       # binary: 5
    ("1:30.5", "0"),      # base-60 float: 90.5
    ("1000", "1:30"),     # deferred 90
    ("!!int 010", "0"),
    ("!!int 1:30", "0"),
    ("1000", "!!int 12:30:00"),
    ("1000", "!!float 1:30.5"),
])
def test_load_refuses_yaml11_base60_and_octal(tmp_path, ooip, deferred):
    p = tmp_path / "in.yml"
    p.write_text(_ROW.format(ooip=ooip, deferred=deferred))
    with pytest.raises((TypeError, ValueError)):
        load_field_recoveries(p)


@pytest.mark.parametrize("text, value", [
    ("1000", 1000.0), ("0", 0.0), ("-0", 0.0), ("+5", 5.0), ("1_000", 1000.0),
    ("!!int 10", 10), ("!!float 1.5", 1.5),
    ("1000.0", 1000.0), ("1.5e+3", 1500.0), (".5", 0.5), ("-3", -3.0),
])
def test_load_keeps_plain_decimal_numbers(tmp_path, text, value):
    from digitalmodel.field_development.stranded_barrels import _load_yaml_text
    assert _load_yaml_text(f"x: {text}\n") == {"x": value}


def test_load_still_refuses_nan_inf_null_and_dates(tmp_path):
    p = tmp_path / "in.yml"
    for bad, err in ((".nan", ValueError), (".inf", ValueError), ("~", TypeError),
                     ("2026-01-01", TypeError), ("true", TypeError)):
        p.write_text(_ROW.format(ooip=bad, deferred="0"))
        with pytest.raises(err):
            load_field_recoveries(p)
    p.write_text(_ROW.format(ooip="1000", deferred="8"))
    assert load_field_recoveries(p)[0].deferred_mmbbl == 8.0


# --- hand-built StrandedBarrels volumes are checked (#7099 after-merge read) ---

def _hand_built(low, high):
    from digitalmodel.field_development.stranded_barrels import StrandedBarrels

    return StrandedBarrels(low, high, 0.0, 0.0, 0.0, {})


@pytest.mark.parametrize("low, high", [
    (float("nan"), float("nan")),   # NaN gave share nan and exceeds False
    (float("nan"), 100.0),
    (10.0, float("nan")),
    (500.0, -1.0),                  # negative high gave share_high -0.005
    (-1.0, 100.0),
    (500.0, 100.0),                 # inverted range
    (float("inf"), float("inf")),
    (None, 100.0), (10.0, None),
    (True, 100.0), (10.0, np.bool_(True)),
    (np.timedelta64(1, "D"), 100.0), (dt.timedelta(1), 100.0),
    (dt.datetime(2026, 1, 1), 100.0), (1 + 0j, 100.0),
    ("10", 100.0), (np.ma.masked, 100.0),
])
def test_reconcile_refuses_bad_hand_built_volumes(low, high):
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    with pytest.raises((TypeError, ValueError)):
        reconcile_with_resource(_hand_built(low, high), 200.0, 1000.0)


def test_reconcile_accepts_hand_built_numpy_volumes():
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    c = reconcile_with_resource(_hand_built(np.int64(60), np.float32(260.0)), 200.0, 1000.0)
    # 60 / 1000 = 0.06; 260 / 200 = 1.3
    assert c.share_low == pytest.approx(0.06)
    assert c.share_high == pytest.approx(1.3)
    assert c.exceeds_resource is True
    z = reconcile_with_resource(_hand_built(0.0, 0.0), 200.0, 1000.0)
    assert (z.share_low, z.share_high, z.exceeds_resource) == (0.0, 0.0, False)


@pytest.mark.parametrize("low,high", [
    (260, Fraction(260) + Fraction(1, 10**14)),
    (2**53, 2**53 + 1),
])
def test_exact_resource_ordering_survives_float_ties(low, high):
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    assert float(low) == float(high)
    r = _hand_built(60, high)
    assert reconcile_with_resource(r, low, high).exceeds_resource is True
    with pytest.raises(ValueError, match="stranded_low"):
        reconcile_with_resource(_hand_built(high, low), low, high)
    with pytest.raises(ValueError, match="resource_low"):
        reconcile_with_resource(r, high, low)


def test_reconcile_threshold_is_strict():
    from digitalmodel.field_development.stranded_barrels import reconcile_with_resource

    r = aggregate_stranded_barrels([A, B], 40.0, 80.0)  # high 260 MMbbl
    # 260 / 260 = 1.0; equal is not above, per the strict ">".
    at = reconcile_with_resource(r, 260.0, 1000.0)
    assert at.share_high == pytest.approx(1.0)
    assert at.exceeds_resource is False
    below = reconcile_with_resource(r, np.nextafter(260.0, 0.0), 1000.0)
    assert below.exceeds_resource is True
