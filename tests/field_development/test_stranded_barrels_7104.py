"""Issue #7104, stranded_barrels module report: hand case and F1 (overflowing results)."""

import pytest

from digitalmodel.field_development.stranded_barrels import (
    FieldRecovery,
    aggregate_stranded_barrels,
    reconcile_with_resource,
)


def hand_fields():
    # [H] synthetic fields chosen for arithmetic only; not real fields.
    return [FieldRecovery("A", 500.0, 0.25, 0.30, 0.40),
            FieldRecovery("B", 200.0, 0.45, 0.40, 0.50, deferred_mmbbl=3.0)]


def test_hand_case():
    r = aggregate_stranded_barrels(hand_fields(), 50.0, 80.0)
    # A: (0.30 - 0.25) x 500 = 25; (0.40 - 0.25) x 500 = 75.
    # B: 0.40 < 0.45 gives 0; (0.50 - 0.45) x 200 = 10.
    assert r.per_field["A"] == pytest.approx((25.0, 75.0), rel=1e-12)
    assert r.per_field["B"] == pytest.approx((0.0, 10.0), rel=1e-12, abs=1e-12)
    assert (r.stranded_low_mmbbl, r.stranded_high_mmbbl) == pytest.approx((25.0, 85.0), rel=1e-12)
    assert r.deferred_mmbbl == 3.0
    # 25 x 50 / 1e3 = 1.25; 85 x 80 / 1e3 = 6.8 billion USD.
    assert (r.value_low_busd, r.value_high_busd) == pytest.approx((1.25, 6.8), rel=1e-12)
    c = reconcile_with_resource(r, 400.0, 900.0)
    # 25 / 900 = 0.027778; 85 / 400 = 0.2125.
    assert (c.share_low, c.share_high) == pytest.approx((25.0 / 900.0, 0.2125), rel=1e-12)
    assert c.exceeds_resource is False


@pytest.mark.parametrize("fields, low, high", [
    ([FieldRecovery("A", 1e300, 0.0, 0.5, 1.0)], 0.0, 1e300),  # value overflows
    ([FieldRecovery("A", 1e308, 0.0, 1.0, 1.0),
      FieldRecovery("B", 1e308, 0.0, 1.0, 1.0)], 1.0, 1.0),     # volume sum overflows
])
def test_f1_overflowing_aggregate_is_refused(fields, low, high):
    with pytest.raises(ValueError, match="not finite"):
        aggregate_stranded_barrels(fields, low, high)


def test_f1_overflowing_share_is_refused():
    r = aggregate_stranded_barrels(hand_fields(), 50.0, 80.0)
    with pytest.raises(ValueError, match="not finite"):
        reconcile_with_resource(r, 1e-320, 900.0)
