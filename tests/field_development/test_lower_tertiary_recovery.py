"""Reproduce the two-field sensitivity from the public inputs for #894."""

from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.field_development.stranded_barrels import (
    aggregate_stranded_barrels,
    load_field_recoveries,
    reconcile_with_resource,
)

CASE = Path(__file__).resolve().parents[2] / "examples/field_development/lower_tertiary.yml"


def test_field_recovery_proxies_from_oil_share_and_sand_totals():
    rows = {field.name: field for field in load_field_recoveries(CASE)}
    # BSEE 2024 sand OIP in bbl from #893. BOEM Table 4 mean original
    # reserves in MMboe times the field directory's cumulative oil share.
    inputs = {
        "Julia": ([110831885, 191568429, 134160019, 55320121, 206927524], 127.6 * 72 / 73.4),
        "Stones": ([424686060, 309191925, 80102849, 42124969, 60158920], 128.3 * 75.4 / 77.5),
    }
    assert rows.keys() == inputs.keys()
    for name, (sands, ultimate_oil) in inputs.items():
        field = rows[name]
        assert field.ooip_mmbbl == sum(sands) / 1e6
        assert field.observed_recovery == pytest.approx(ultimate_oil / field.ooip_mmbbl, abs=5e-10)
        assert field.analog_recovery_low == rows["Stones"].observed_recovery
        assert field.analog_recovery_high == rows["Julia"].observed_recovery


def test_two_field_range_value_and_wilcox_share():
    fields = load_field_recoveries(CASE)
    case = yaml.safe_load(CASE.read_text(encoding="utf-8"))
    assert case["price_usd_per_bbl"] == [50, 80]
    assert case["resource_mmboe"] == [3000, 15000]
    result = aggregate_stranded_barrels(fields, *case["price_usd_per_bbl"])
    # Only Stones gains at the upper end. Scale Julia's projected oil
    # by the OOIP ratio and subtract Stones' own projected oil.
    gain = 127.6 * 72 / 73.4 * (916264723 / 698807978) - 128.3 * 75.4 / 77.5
    assert result.per_field["Julia"] == (0, 0)
    assert result.per_field["Stones"] == pytest.approx((0, gain), abs=1e-6)
    assert result.stranded_low_mmbbl == result.value_low_busd == 0
    assert result.stranded_high_mmbbl == pytest.approx(gain, abs=1e-6)
    assert result.value_high_busd == pytest.approx(gain * 80 / 1000, abs=1e-7)
    check = reconcile_with_resource(result, *case["resource_mmboe"])
    assert check.share_low == 0
    assert check.share_high == pytest.approx(gain / 3000, abs=1e-9)
    assert not check.exceeds_resource


def test_case_refuses_missing_recovery_column_and_nan(tmp_path):
    case = yaml.safe_load(CASE.read_text(encoding="utf-8"))
    fields = load_field_recoveries(CASE)
    aggregate_stranded_barrels(fields, np.int32(50), np.int32(80))
    path = tmp_path / "invalid.yml"
    for row in case["fields"]:
        row.pop("observed_recovery")
    path.write_text(yaml.safe_dump(case), encoding="utf-8")
    with pytest.raises(ValueError, match="observed_recovery"):
        load_field_recoveries(path)
    for row in case["fields"]:
        row["observed_recovery"] = np.nan
    path.write_text(yaml.safe_dump(case), encoding="utf-8")
    with pytest.raises(ValueError, match="observed_recovery"):
        load_field_recoveries(path)
