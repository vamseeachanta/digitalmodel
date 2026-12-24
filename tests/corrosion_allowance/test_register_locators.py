"""Clause locators for the API 570 / API 579 register rows (#6025).

Locators as listed by the publishers:
  API ICP 570 Body of Knowledge, Feb 2022, Feb 2023 (4th edition) and Feb 2026
  (5th edition): corrosion rates 7.1.2, remaining life 7.2, inspection interval
  6.3.3 and Table 1.
  ASME FFS-1 / API 579-1 2021 table of contents: 4.4 is "Assessment Techniques
  and Acceptance Criteria"; 2C.2.8 "Determination of Metal Loss and Future
  Corrosion Allowance"; 2C.2.9 "Treatment of Metal Loss and Future Corrosion
  Allowance".
"""

from __future__ import annotations

import math

import numpy as np
import pytest
import yaml

from digitalmodel.corrosion_allowance import load_register, rate_from_readings, remaining_life_api570
from digitalmodel.corrosion_allowance.remaining_life import FCA_KEY, INTERVAL_KEY, LIFE_KEY, RATE_KEY
from digitalmodel.corrosion_allowance.sources import REGISTER_PATH
from digitalmodel.current_loads.sources import parse_register

T_REQ = 15.0 * 323.9 / (2 * 0.72 * 358.5)  # 9.41132 mm, as in test_corrosion_allowance.py


@pytest.mark.parametrize(
    ("key", "locator", "stale"),
    [
        ("api570.rate.two_readings", "7.1.2", "7.1.1"),
        ("api570.remaining_life", "7.2", "7.1.1"),
        ("api570.interval.half_life", "6.3.3", None),
        ("api579.fca", "2C.2.8", "Sec. 4.4 (future corrosion allowance)"),
    ],
)
def test_register_locator(key, locator, stale):
    entry = load_register()[key]
    assert locator in entry.clause, entry.clause
    if stale is not None:
        assert stale not in entry.clause, entry.clause
    # the locator was taken from publisher lists, not the clause text
    assert entry.clause_status == "to verify"


def test_api579_fca_names_both_annex_2c_paragraphs():
    clause = load_register()[FCA_KEY].clause
    assert "2C.2.8" in clause and "2C.2.9" in clause


def test_remaining_life_basis_carries_new_locators():
    res = remaining_life_api570(12.7, 12.1, 8.0, T_REQ)
    rate_cite, life_cite, interval_cite = res.basis
    assert "7.1.2" in rate_cite and "7.1.1" not in rate_cite
    assert "7.2" in life_cite and "7.1.1" not in life_cite
    assert "Table 1" in interval_cite
    assert all(c.endswith("[to verify]") for c in res.basis)
    # numbers unchanged by the locator fix
    assert res.remaining_life_yr == pytest.approx(35.849, abs=5e-4)


def test_newer_editions_recorded_without_changing_the_held_edition():
    with open(REGISTER_PATH, encoding="utf-8") as fh:
        docs = yaml.safe_load(fh)["documents"]
    assert docs["api-570"]["edition"] == "4th edition (2016)"
    assert "5th edition" in docs["api-570"]["later_editions"]
    assert docs["norsok-m001"]["edition"] == "Rev. 4 (2004)"
    assert "M-001:2025" in docs["norsok-m001"]["later_editions"]
    assert "2025-09" in docs["dnv-rp-f101"]["later_editions"]


def test_numpy_int32_readings():
    res = remaining_life_api570(np.int32(13), np.int32(12), np.int32(8), T_REQ)
    assert res.rate_mm_per_yr == pytest.approx(0.125)
    assert "7.1.2" in res.basis[0]


@pytest.mark.parametrize("bad", [math.nan, math.inf])
def test_nan_reading_rejected(bad):
    with pytest.raises(ValueError):
        rate_from_readings(12.7, bad, 8.0)


def test_row_missing_clause_is_rejected():
    with open(REGISTER_PATH, encoding="utf-8") as fh:
        data = yaml.safe_load(fh)
    del data["values"][RATE_KEY]["clause"]
    with pytest.raises(ValueError, match="clause is required"):
        parse_register(data)
    # the keys bound by remaining_life.py are all present
    reg = load_register()
    assert {RATE_KEY, LIFE_KEY, INTERVAL_KEY, FCA_KEY} <= set(reg)
