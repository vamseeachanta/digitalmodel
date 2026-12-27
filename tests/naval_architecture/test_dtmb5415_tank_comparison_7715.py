"""DTMB 5415 screen. Hand checks in docs/examples/dtmb5415-tank.md."""

import hashlib
import importlib.util
import json
import math
import os
from pathlib import Path

import pytest

from digitalmodel.naval_architecture import dtmb5415_particulars as dp
from digitalmodel.naval_architecture.dtmb5415_tank_comparison import (
    dtmb5415_tank_comparison,
)


def test_insean_series_and_limit():
    result = dtmb5415_tank_comparison(cstern=0)
    json.dumps(result, allow_nan=False)
    assert result["status"] == "provisional"
    assert "assumed" in " ".join(result["assumptions"])
    assert "not established" in result["primary_readback"]
    assert result["lcb_percent_lwl_forward"] == pytest.approx(-0.513692)
    assert result["form_factor_1_plus_k1"] == pytest.approx(1.105578)
    points = result["points"]
    # olivieri_ct.csv lines 11, 24, 29, 33, 35-36, 42, 52-54.
    assert [p["froude_lpp"] for p in points] == [
        0.1,
        0.2,
        0.25,
        0.28,
        0.3,
        0.35,
        0.4,
        0.41,
    ]
    assert [p["ct_efd"] for p in points] == pytest.approx(
        [0.00402, 0.00395, 0.00407, 0.00423, 0.00444, 0.00484, 0.006335, 0.00667]
    )
    assert [p["runs"] for p in points] == [1, 1, 1, 1, 2, 1, 2, 1]
    assert [p["percent_difference"] for p in points[:-1]] == pytest.approx(
        [1.330956, -6.159505, -1.831512, 3.471220, -1.692220, -3.073888, -4.195887],
        abs=1e-6,
    )
    high = points[-1]
    assert high["froude_lwl"] > 0.4
    assert high["status"] == "not evaluated"
    assert "0.4" in high["reason"]
    assert high["ct_holtrop"] is high["percent_difference"] is None


def test_low_speed_includes_transom():
    point = dtmb5415_tank_comparison(cstern=0)["points"][0]
    assert point["ct_transom"] == pytest.approx(0.00014812644)
    assert point["ct_holtrop"] == pytest.approx(0.00407350443)


@pytest.mark.parametrize(
    "stern, difference", [(-10, 1.154568), (0, 3.471220), (10, 5.787871)]
)
def test_design_point(stern, difference):
    result = dtmb5415_tank_comparison(cstern=stern)
    point = result["points"][3]
    assert point["froude_lpp"] == 0.28
    assert point["speed_m_s"] == pytest.approx(2.09690337)
    assert point["cf_ittc57"] == pytest.approx(0.00291074831)
    assert point["ct_viscous"] == pytest.approx(0.00326647863 * (1 + 0.003 * stern))
    assert point["ct_wave"] == pytest.approx(0.00111035395)
    assert point["ct_transom"] == 0
    assert point["ct_holtrop"] == pytest.approx(
        0.00437683258 + 0.00326647863 * 0.003 * stern
    )
    assert point["percent_difference"] == pytest.approx(difference, abs=1e-6)


@pytest.mark.parametrize(
    "value", [None, True, False, "0", math.nan, math.inf, -math.inf, -10.01, 11]
)
def test_invalid_stern(value):
    with pytest.raises(ValueError, match="cstern"):
        dtmb5415_tank_comparison(cstern=value)


@pytest.mark.parametrize(
    "field, value",
    [
        ("ct", None),
        ("ct", 0),
        ("ct", math.nan),
        ("ct", True),
        ("ct", "0.00423"),
        ("cf", 0.0035),
        ("reynolds", -1),
        ("froude", 0.5),
        ("line", 99),
    ],
)
def test_invalid_run_cannot_drop_out_of_comparison(monkeypatch, field, value):
    sources, runs = dp.tank_records()
    runs[-1][field] = value  # even the speed outside the regression must be checked
    monkeypatch.setattr(dp, "tank_records", lambda: (sources, runs))
    with pytest.raises((TypeError, ValueError)):
        dtmb5415_tank_comparison(cstern=0)


def test_source_provenance_and_repeats():
    sources, runs = dp.tank_records()
    assert all(s["retrieved"] and s["locator"] for s in sources.values())
    assert sources["tank"]["sha256"] == (
        "b3cbe628dce2bf2c928355a8c00f8063fb45415677f6a7d269c2afaec40db307"
    )
    assert [row["ct"] for row in runs if row["froude"] == 0.3] == [0.00445, 0.00443]
    assert [row["ct"] for row in runs if row["froude"] == 0.4] == [0.00635, 0.00632]


# Verbatim source lines of olivieri_ct.csv at commit 3e1ee8ae (read back
# 27 Dec 2026, file SHA-256 b3cbe628...db307 matched sources.yml).
SOURCE_LINES = {
    1: "Fr,CTM,Re,CF",
    11: "0.100,4.02E-03,4.27E+06,3.50E-03",
    24: "0.200,3.95E-03,8.55E+06,3.08E-03",
    29: "0.250,4.07E-03,1.07E+07,2.97E-03",
    33: "0.280,4.23E-03,1.19E+07,2.91E-03",
    35: "0.300,4.45E-03,1.28E+07,2.88E-03",
    36: "0.300,4.43E-03,1.28E+07,2.88E-03",
    42: "0.350,4.84E-03,1.49E+07,2.80E-03",
    52: "0.400,6.35E-03,1.71E+07,2.74E-03",
    53: "0.400,6.32E-03,1.71E+07,2.74E-03",
    54: "0.410,6.67E-03,1.75E+07,2.73E-03",
}


def _reader():
    path = Path(__file__).resolve().parents[2] / "scripts/validation/read_dtmb5415_tank.py"
    spec = importlib.util.spec_from_file_location("read_dtmb5415_tank", path)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_runs_match_verbatim_source_lines():
    sources, runs = dp.tank_records()
    assert sources["tank"]["lines"] == [n for n in SOURCE_LINES if n > 1]
    expected = []
    for line in sources["tank"]["lines"]:
        fr, ct, re, cf = (float(v) for v in SOURCE_LINES[line].split(","))
        expected.append(
            {"line": line, "froude": fr, "ct": ct, "reynolds": re, "cf": cf}
        )
    assert runs == expected


@pytest.mark.skipif(
    not os.environ.get("DTMB5415_CSV"), reason="DTMB5415_CSV not set"
)
def test_pinned_csv_rerun_matches_runs():
    """Set DTMB5415_CSV to the downloaded olivieri_ct.csv (sources.yml url)."""
    data = Path(os.environ["DTMB5415_CSV"]).read_bytes()
    sources, runs = dp.tank_records()
    assert hashlib.sha256(data).hexdigest() == sources["tank"]["sha256"]
    lines = data.decode("ascii").splitlines()
    assert {n: lines[n - 1] for n in SOURCE_LINES} == SOURCE_LINES
    assert _reader().extract(data) == runs
