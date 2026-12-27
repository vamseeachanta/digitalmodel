# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""money_year on build_economics_schedule (issue #3961, item 3).

worldenergydata is replaced by stub modules, so the test runs without the
sibling repository: a CashFlowSchedule record, and an IndexAdjustment that
returns a fixed factor. The CostPredictor and decommissioning imports fail on
the stub package, so the 2024-basis digitalmodel benchmarks are used.
"""

import sys
import types
from dataclasses import dataclass

import pytest

from digitalmodel.field_development.capex_estimator import estimate_capex
from digitalmodel.field_development.concept_selection import HostType
from digitalmodel.field_development.economics import (
    EconomicsInput,
    FiscalRegime,
    build_economics_schedule,
)
from digitalmodel.field_development.opex_estimator import estimate_opex

FACTOR = 1.25


@dataclass
class _Factor:
    factor: float
    index_used: str
    note: str
    trace: tuple


@dataclass
class _Schedule:
    years: list
    capex: list
    revenue: list
    opex: list
    carbon_cost: list
    emission_tco2_per_period: list


@pytest.fixture
def stub_wed(monkeypatch):
    calls = []

    class IndexAdjustment:
        def factor(self, source_year, target_year):
            calls.append((source_year, target_year))
            return _Factor(FACTOR, "ppi_stub", "stub note", ({"method": "held"},))

    names = [
        "worldenergydata",
        "worldenergydata.cost",
        "worldenergydata.cost.calibration",
        "worldenergydata.cost.calibration.index_adjustment",
        "worldenergydata.decommissioning",  # mask any cached live ABEX estimator
        "worldenergydata.economics",
        "worldenergydata.economics.dcf",
    ]
    for name in names:
        module = types.ModuleType(name)
        module.__path__ = []
        monkeypatch.setitem(sys.modules, name, module)
    sys.modules[
        "worldenergydata.cost.calibration.index_adjustment"
    ].IndexAdjustment = IndexAdjustment
    sys.modules["worldenergydata.economics.dcf"].CashFlowSchedule = _Schedule
    return calls


def _inp(**kw) -> EconomicsInput:
    base = dict(
        field_name="Test Field Alpha",
        water_depth_m=1200.0,
        host_type="TLP",
        production_capacity_bopd=80_000.0,
        oil_price_usd_per_bbl=70.0,
        discount_rate=0.10,
        fiscal_regime=FiscalRegime.US,
        field_life_years=10,
    )
    base.update(kw)
    return EconomicsInput(**base)


def test_default_is_2024_basis(stub_wed):
    sched = build_economics_schedule(_inp())
    capex_mm = estimate_capex(HostType.TLP, 80_000.0, 1200.0).base_usd_bn * 1000.0
    assert sched.capex[0] == pytest.approx(capex_mm * 0.30 * 1e6)
    assert stub_wed == []


def test_money_year_restates_benchmark_capex_opex_and_abex(stub_wed):
    base = build_economics_schedule(_inp())
    restated = build_economics_schedule(_inp(), money_year=2026)
    # Hand value: 2024 benchmark times the index factor (the estimator rounds
    # each figure to 3 decimals of USD bn, so the ratio holds to 1e-3).
    capex_bn = estimate_capex(HostType.TLP, 80_000.0, 1200.0, money_year=2026).base_usd_bn
    assert capex_bn / estimate_capex(HostType.TLP, 80_000.0, 1200.0).base_usd_bn == (
        pytest.approx(FACTOR, rel=1e-3)
    )
    assert restated.capex[0] == pytest.approx(capex_bn * 1000.0 * 0.30 * 1e6)
    opex_mm = estimate_opex(HostType.TLP, 80_000.0, 5, money_year=2026).base_usd_mm_per_yr
    assert restated.opex[1] / base.opex[1] == pytest.approx(
        opex_mm / estimate_opex(HostType.TLP, 80_000.0, 5).base_usd_mm_per_yr
    )
    assert restated.opex[1] / base.opex[1] == pytest.approx(FACTOR, rel=1e-3)
    # Final year carries the 7 % ABEX fallback, which follows the CAPEX.
    assert restated.capex[-1] == pytest.approx(capex_bn * 1000.0 * 0.07 * 1e6)
    # Revenue is not a cost and does not move.
    assert restated.revenue == base.revenue
    assert (2024, 2026) in stub_wed


def test_supplied_costs_are_not_restated(stub_wed):
    inp = _inp(capex_usd_mm=1000.0, abex_usd_mm=50.0, opex_usd_per_bbl=10.0)
    base = build_economics_schedule(inp)
    restated = build_economics_schedule(inp, money_year=2026)
    assert restated.capex == base.capex
    assert restated.opex == base.opex
    assert restated.capex[0] == pytest.approx(1000.0 * 0.30 * 1e6)


def test_bad_money_year_rejected_even_with_supplied_costs(stub_wed):
    inp = _inp(capex_usd_mm=1000.0, abex_usd_mm=50.0, opex_usd_per_bbl=10.0)
    with pytest.raises(ValueError, match="money_year must be an integer"):
        build_economics_schedule(inp, money_year="2026")
    with pytest.raises(ValueError, match="money_year must be an integer"):
        build_economics_schedule(inp, money_year=True)


def test_money_year_is_keyword_only(stub_wed):
    with pytest.raises(TypeError):
        build_economics_schedule(_inp(), None, None, None, 2026)


def _drop_index(monkeypatch):
    """Remove only the cost index; the DCF stub stays importable."""
    monkeypatch.delitem(
        sys.modules, "worldenergydata.cost.calibration.index_adjustment"
    )


def test_missing_index_rejects_money_year_on_benchmark_costs(stub_wed, monkeypatch):
    # Review round 2: without the index the benchmark would stay on the 2024
    # basis (CAPEX year 0 1,049.70 MM either way) while the caller asked for
    # 2026. The schedule carries no basis text, so it must refuse instead.
    _drop_index(monkeypatch)
    with pytest.raises(ImportError, match="money_year=2026"):
        build_economics_schedule(_inp(), money_year=2026)


def test_missing_index_rejects_money_year_on_opex_benchmark_alone(
    stub_wed, monkeypatch
):
    _drop_index(monkeypatch)
    inp = _inp(capex_usd_mm=1000.0, abex_usd_mm=50.0)
    with pytest.raises(ImportError, match="OPEX"):
        build_economics_schedule(inp, money_year=2026)


def test_missing_index_rejects_money_year_on_capex_benchmark_alone(
    stub_wed, monkeypatch
):
    _drop_index(monkeypatch)
    inp = _inp(abex_usd_mm=50.0, opex_usd_per_bbl=10.0)
    with pytest.raises(ImportError, match="CAPEX"):
        build_economics_schedule(inp, money_year=2026)


def test_missing_index_allowed_when_nothing_needs_restating(stub_wed, monkeypatch):
    _drop_index(monkeypatch)
    inp = _inp(capex_usd_mm=1000.0, abex_usd_mm=50.0, opex_usd_per_bbl=10.0)
    base = build_economics_schedule(inp)
    requested = build_economics_schedule(inp, money_year=2026)
    assert requested.capex == base.capex
    assert requested.opex == base.opex


def test_missing_index_without_money_year_keeps_2024_basis(stub_wed, monkeypatch):
    _drop_index(monkeypatch)
    sched = build_economics_schedule(_inp())
    capex_mm = estimate_capex(HostType.TLP, 80_000.0, 1200.0).base_usd_bn * 1000.0
    assert sched.capex[0] == pytest.approx(capex_mm * 0.30 * 1e6)
