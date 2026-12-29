# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Public unit-rate adapter for the pipeline cost model (#3962); fixture rows only.

All rates are synthetic. Hand calculations:
800 USD/t = 800/1000 = 0.8 USD/kg. 1814.36948 USD/short ton = 1814.36948/907.18474
= 2.0 USD/kg (short ton = 2000 * 0.45359237 kg). 800 USD/t (2020) * 1.25 = 1.0 USD/kg.
Pipeline 1000 m, OD 0.5 m, wall 0.025 m (OD = 20 t), 7850 kg/m^3: area =
pi*0.025*0.475 = 0.011875 pi m^2; mass = 93218.75 pi kg; steel at 0.8 USD/kg
= 74575 pi USD.
"""

from datetime import date, timedelta
from decimal import Decimal
from math import isclose, nan, pi
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.economics import public_rate_basis as prb
from digitalmodel.economics.pipeline_cost_model import estimate_pipeline_cost


def _row(**overrides):
    row = {
        "RATE_ID": "pipe-fixture", "CATEGORY": "line_pipe", "UNIT": "per_tonne",
        "CURRENCY": "USD", "MONEY_YEAR": "2020", "VALUE_KIND": "point",
        "RATE_VALUE": "800", "SCOPE": "supply_only", "PROVENANCE": "reported",
        "SOURCE_URL": "https://example.org/rate", "ACCESSED_DATE": "2026-12-01",
    }
    row.update(overrides)
    return row


class _Escalator:
    def __init__(self, factor):
        self.calls = []
        self.value = factor

    def factor(self, base, target, *, public_only):
        self.calls.append((base, target, public_only))
        return SimpleNamespace(factor=self.value, index_used="ppi_blend")


def test_worked_example_steel_cost_traced_to_source():
    rate = prb.steel_rate_per_kg(_row(), money_year=2020)
    result = estimate_pipeline_cost(
        length_m=1000, outer_diameter_m=0.5, wall_thickness_m=0.5 / 20,
        steel_density_kg_m3=7850, steel_rate_per_kg=rate.value,
        coating_rate_per_m2=0, joint_length_m=12, weld_ndt_rate_per_weld=0,
        currency=rate.currency, input_provenance=rate.provenance,
    )
    assert isclose(result.steel_cost, 74575 * pi, rel_tol=1e-12)
    assert "pipe-fixture" in result.inputs.input_provenance
    assert "https://example.org/rate" in result.inputs.input_provenance
    assert "2026-12-01" in result.inputs.input_provenance


def test_short_ton_and_plate():
    rate = prb.steel_rate_per_kg(
        _row(UNIT="per_short_ton", RATE_VALUE="1814.36948", CATEGORY="steel_plate"),
        money_year=2020,
    )
    assert isclose(rate.value, 2.0, rel_tol=1e-12)


@pytest.mark.parametrize("year", [2024, np.int32(2024), np.int64(2024), "2024",
                                  2024.0, Decimal("2024")])
def test_restated_with_public_only_blended_index(year):
    esc = _Escalator(1.25)
    rate = prb.steel_rate_per_kg(_row(), money_year=year, escalator=esc)
    assert esc.calls == [(2020, 2024, True)]
    assert isclose(rate.value, 1.0, rel_tol=1e-12) and rate.money_year == 2024
    assert "blended-index" in rate.index_basis


def test_year_edges():
    for year in (1950, 2100):
        prb.steel_rate_per_kg(_row(MONEY_YEAR=str(year)), money_year=year)
    for year in (1949, 2101, 2020.5, True, np.bool_(True), nan, None, "20x0",
                 1 + 2j):
        with pytest.raises((ValueError, TypeError)):
            prb.steel_rate_per_kg(_row(), money_year=year, escalator=_Escalator(1.0))


@pytest.mark.parametrize("overrides", [
    {"PROVENANCE": "todo"}, {"CATEGORY": "installation"}, {"SCOPE": "epci_line"},
    {"VALUE_KIND": "range"}, {"UNIT": "mm_per_km"}, {"RATE_VALUE": "nan"},
    {"RATE_VALUE": "inf"}, {"RATE_VALUE": "0"}, {"RATE_VALUE": "-5"},
    {"RATE_VALUE": "8OO"}, {"RATE_VALUE": ""}, {"RATE_VALUE": None},
    {"RATE_VALUE": 800}, {"SOURCE_URL": ""}, {"ACCESSED_DATE": None},
    {"MONEY_YEAR": "20.0"}, {"CURRENCY": "usd"}, {"RATE_VALUE": "1e-400"},
])
def test_refused_rows(overrides):
    with pytest.raises(ValueError):
        prb.steel_rate_per_kg(_row(**overrides), money_year=2020)


def test_missing_column_and_non_dict_row():
    row = _row()
    del row["SOURCE_URL"]
    for bad in (row, None, ["800"]):
        with pytest.raises(ValueError):
            prb.steel_rate_per_kg(bad, money_year=2020)


@pytest.mark.parametrize("factor", [nan, 0.0, -1.0, None, True])
def test_bad_escalation_refused(factor):
    with pytest.raises((ValueError, TypeError)):
        prb.steel_rate_per_kg(_row(), money_year=2024, escalator=_Escalator(factor))


def test_year_change_needs_escalator_and_usd():
    with pytest.raises(ValueError):
        prb.steel_rate_per_kg(_row(), money_year=2024)
    with pytest.raises(ValueError):
        prb.steel_rate_per_kg(_row(CURRENCY="EUR"), money_year=2024,
                              escalator=_Escalator(1.1))


def test_load_public_rates_without_package(monkeypatch):
    import sys

    monkeypatch.setitem(sys.modules, "worldenergydata.cost.unit_rates", None)
    with pytest.raises(ImportError, match="worldenergydata"):
        prb.load_public_rates()


@pytest.mark.parametrize("code", ["N/A", "US$", "US1", "ZZZ", "XXX", "XTS"])
def test_unsupported_currency(code):
    with pytest.raises(ValueError, match="CURRENCY"):
        prb.steel_rate_per_kg(_row(CURRENCY=code), money_year=2020)


@pytest.mark.parametrize("key, value", [
    ("ACCESSED_DATE", "12:34"), ("ACCESSED_DATE", "2026-02-30"),
    ("ACCESSED_DATE", "2023-02-29"), ("ACCESSED_DATE", "20261201"),
    ("ACCESSED_DATE", "2026-W01-1"), ("ACCESSED_DATE", "2026-12-01T12:34"),
    ("SOURCE_URL", "N/A"), ("SOURCE_URL", "https:///rate"),
    ("SOURCE_URL", "https://bad host.org"), ("SOURCE_URL", "https://example.org:99999"),
    ("SOURCE_URL", "https://example.org/%xy"), ("SOURCE_URL", "ftp://example.org/rate"),
    ("SOURCE_URL", "https://.org/rate"), ("SOURCE_URL", "https://[bad"),
    ("RATE_VALUE", "8_00"), ("RATE_VALUE", "８００"), ("MONEY_YEAR", "２０２０"),
])
def test_malformed_row_text(key, value):
    with pytest.raises(ValueError, match=key):
        prb.steel_rate_per_kg(_row(**{key: value}), money_year=2020)


def test_access_date_allows_today_and_rejects_tomorrow():
    today = date.today()
    rate = prb.steel_rate_per_kg(_row(ACCESSED_DATE=today.isoformat()), money_year=2020)
    assert rate.accessed_date == today.isoformat()
    tomorrow = today + timedelta(days=1)
    with pytest.raises(ValueError, match="ACCESSED_DATE"):
        prb.steel_rate_per_kg(_row(ACCESSED_DATE=tomorrow.isoformat()), money_year=2020)


@pytest.mark.parametrize("suffix", [
    '?edition=1"', "?item={id}", '?edition=1&item="bad"', "?item=[id]",
    '#edition=1"', "#item={id}", "?edition=1#item={id}", "#page=1#extra",
])
def test_malformed_query_or_fragment(suffix):
    with pytest.raises(ValueError, match="SOURCE_URL"):
        prb.steel_rate_per_kg(_row(SOURCE_URL="https://example.org/rate" + suffix),
                              money_year=2020)


def test_encoded_query_and_fragment_preserved():
    url = "https://example.org/rate?edition=1%22&item=%7Bid%7D#page/2?item=%7bid%7d%22"
    rate = prb.steel_rate_per_kg(_row(SOURCE_URL=url), money_year=np.int32(2020))
    assert rate.source_url == url and url in rate.provenance


def test_calendar_date_and_same_year_currency_preserved():
    url = "https://example.org/rate%20sheet.pdf?edition=1#page=3"
    row = _row(ACCESSED_DATE="2024-02-29", SOURCE_URL=url, CURRENCY="EUR")
    rate = prb.steel_rate_per_kg(row, money_year=np.int32(2020))
    assert rate.value == 0.8 and rate.currency == "EUR"
    assert url in rate.provenance and "2024-02-29" in rate.provenance


@pytest.mark.parametrize("index, factor, description, expected", [
    ("index_cpi[2020:2026]", 125 / 100, "CPI", 1.0),
    ("(0.5*index_ppi_machinery[2020:2026]+0.5*index_ppi_drilling[2020:2026])",
     (150 / 100 + 300 / 100) / 2, "PPI blended-index", 1.8),
])
def test_public_index_provenance(index, factor, description, expected):
    result = SimpleNamespace(factor=factor, index_used=index)
    esc = SimpleNamespace(factor=lambda *args, **kwargs: result)
    rate = prb.steel_rate_per_kg(_row(), money_year=2026, escalator=esc)
    assert rate.value == pytest.approx(expected)
    assert f"{index}; {description}" in rate.provenance
    assert ("blended-index" in rate.provenance) == ("PPI" in description)


def test_missing_or_unrecognized_public_index():
    for result in (SimpleNamespace(factor=1.25), SimpleNamespace(factor=1.25, index_used=" "),
                   SimpleNamespace(factor=1.25, index_used="index_cpi[2019:2026]"),
                   SimpleNamespace(factor=1.25, index_used="unknown")):
        esc = SimpleNamespace(factor=lambda *args, **kwargs: result)
        with pytest.raises(ValueError, match="index_used"):
            prb.steel_rate_per_kg(_row(), money_year=2026, escalator=esc)


def test_missing_fields_and_invalid_scalar_types():
    invalid = (True, np.bool_(True), np.ma.masked, np.ma.array(2020, mask=True),
               nan, None, np.timedelta64(2020, "D"), np.datetime64("2020-01-01"),
               2020 + 0j, "garbage")
    for key in _row():
        row = _row()
        del row[key]
        with pytest.raises(ValueError):
            prb.steel_rate_per_kg(row, money_year=2020)
        for value in invalid[:-1]:
            with pytest.raises(ValueError):
                prb.steel_rate_per_kg(_row(**{key: value}), money_year=2020)
    for value in invalid:
        with pytest.raises((TypeError, ValueError)):
            prb.steel_rate_per_kg(_row(), money_year=value, escalator=_Escalator(1))
        with pytest.raises((TypeError, ValueError)):
            prb.steel_rate_per_kg(_row(), money_year=2026, escalator=_Escalator(value))
        with pytest.raises((TypeError, ValueError)):
            prb.steel_rate_per_kg(_row(), money_year=2026, escalator=value)
