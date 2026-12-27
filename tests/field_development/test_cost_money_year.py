# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Money-year restatement of the 2024-basis screening CAPEX and OPEX (issue #3961)."""

import builtins
import sys
import types
from dataclasses import dataclass, field

import pytest

from digitalmodel.field_development import capex_estimator, opex_estimator
from digitalmodel.field_development.concept_selection import HostType

DISCLOSURE = "screening assumption, not sourced; "
HOSTS = [
    HostType.TLP,
    HostType.SPAR,
    HostType.SEMI,
    HostType.FPSO,
    HostType.SUBSEA_TIEBACK,
    HostType.DRY_TREE_UNIT,
]
PARTIAL_NOTE = (
    "PARTIAL YEAR 2026 print. Provisional partial-year means; seasonal/timing bias."
)


@dataclass
class _Factor:
    factor: float
    index_used: str
    note: str
    trace: tuple


@dataclass
class _Stub:
    """Stands in for worldenergydata IndexAdjustment and records each call."""

    factor_value: float = 1.25
    note: str = "stub note"
    trace: tuple = ({"method": "held_print_mean"},)
    init_error: Exception | None = None
    factor_error: Exception | None = None
    calls: list = field(default_factory=list)

    def install(self, monkeypatch):
        stub = self

        class IndexAdjustment:
            def __init__(self):
                if stub.init_error is not None:
                    raise stub.init_error

            def factor(self, source_year, target_year):
                stub.calls.append((source_year, target_year))
                if stub.factor_error is not None:
                    raise stub.factor_error
                return _Factor(stub.factor_value, "ppi_stub", stub.note, stub.trace)

        names = [
            "worldenergydata",
            "worldenergydata.cost",
            "worldenergydata.cost.calibration",
            "worldenergydata.cost.calibration.index_adjustment",
        ]
        for name in names:
            module = types.ModuleType(name)
            module.__path__ = []
            monkeypatch.setitem(sys.modules, name, module)
        sys.modules[names[-1]].IndexAdjustment = IndexAdjustment
        return self


@pytest.fixture
def stub(monkeypatch):
    return _Stub().install(monkeypatch)


@pytest.fixture
def import_attempts(monkeypatch):
    """Block every worldenergydata import and record each attempt."""
    real_import = builtins.__import__
    attempts = []

    def blocked(name, *args, **kwargs):
        if name == "worldenergydata" or name.startswith("worldenergydata."):
            attempts.append(name)
            raise ModuleNotFoundError("worldenergydata unavailable")
        return real_import(name, *args, **kwargs)

    monkeypatch.setattr(builtins, "__import__", blocked)
    return attempts


def _capex(host=HostType.TLP, **kwargs):
    distance = 30.0 if host is HostType.SUBSEA_TIEBACK else None
    return capex_estimator.estimate_capex(
        host, 100_000, 1500, tieback_distance_km=distance, **kwargs
    )


def _capex_amounts(est):
    return (est.low_usd_bn, est.base_usd_bn, est.high_usd_bn)


def _opex_amounts(est):
    return (est.low_usd_mm_per_yr, est.base_usd_mm_per_yr, est.high_usd_mm_per_yr)


def test_capex_is_restated_with_index_path(stub):
    est = _capex(money_year=2026)
    # Capacity and depth factors are 1 at 100 000 bopd and 1500 m: (2, 4, 6) x 1.25.
    assert _capex_amounts(est) == (2.5, 5.0, 7.5)
    assert stub.calls == [(2024, 2026)]
    assert est.basis.startswith(DISCLOSURE)
    assert "restated to 2026 USD" in est.basis
    assert "1.2500" in est.basis
    assert "via ppi_stub" in est.basis
    assert est.basis.endswith("Index note: stub note")
    assert "not escalated" not in est.basis
    assert "[unsourced]" in est.basis and "Mars TLP" in est.basis


def test_opex_is_restated_with_index_path(stub):
    est = opex_estimator.estimate_opex(HostType.TLP, 100_000, 5, money_year=2026)
    # Capacity factor 1 and age factor 1 at year 5: (80, 160, 260) x 1.25.
    assert _opex_amounts(est) == (100.0, 200.0, 325.0)
    # 200e6 USD / (100 000 bbl/d x 365 d) = 5.479 USD/bbl.
    assert est.opex_per_bbl_usd == 5.48
    assert est.basis.startswith(DISCLOSURE)
    assert "restated to 2026 USD" in est.basis
    assert est.basis.endswith("Index note: stub note")


def test_tieback_capex_is_restated(stub):
    est = _capex(HostType.SUBSEA_TIEBACK, money_year=2026)
    # Main values (0.62, 1.05, 1.48) x 1.25; 1.3125 is exact and rounds half-to-even.
    assert _capex_amounts(est) == (0.775, 1.312, 1.85)
    assert "restated to 2026 USD" in est.basis


def test_extrapolated_index_year_is_refused(stub):
    stub.trace = ({"method": "held_print_mean"}, {"method": "extrapolated"})
    with pytest.raises(ValueError, match="outside held index coverage"):
        _capex(money_year=2027)
    with pytest.raises(ValueError, match="outside held index coverage"):
        opex_estimator.estimate_opex(HostType.TLP, 100_000, 5, money_year=2027)


def test_partial_year_index_is_flagged_and_note_kept(stub):
    stub.note = PARTIAL_NOTE
    for est in (
        _capex(money_year=2026),
        opex_estimator.estimate_opex(HostType.TLP, 100_000, 5, money_year=2026),
    ):
        assert "provisional partial-year index" in est.basis
        assert est.basis.endswith(f"Index note: {PARTIAL_NOTE}")


def test_without_worldenergydata_amounts_are_not_escalated(import_attempts):
    capex = _capex(money_year=2026)
    opex = opex_estimator.estimate_opex(HostType.TLP, 100_000, 5, money_year=2026)
    assert _capex_amounts(capex) == (2.0, 4.0, 6.0)
    assert _opex_amounts(opex) == (80.0, 160.0, 260.0)
    for est in (capex, opex):
        assert "2024 basis, not escalated" in est.basis
        assert "money_year=2026 requested" in est.basis
        assert "Index note" not in est.basis
    assert import_attempts


@pytest.mark.parametrize("year", [1969, 2041, 2100])
def test_out_of_range_year_refused_even_without_index(year, import_attempts):
    with pytest.raises(ValueError, match="money_year"):
        _capex(money_year=year)
    assert import_attempts == []


@pytest.mark.parametrize("year", [1970, 2040])
def test_without_index_boundary_year_is_echoed(year, import_attempts):
    est = _capex(money_year=year)
    assert _capex_amounts(est) == (2.0, 4.0, 6.0)
    assert f"money_year={year} requested" in est.basis


@pytest.mark.parametrize("factor", [None, True, "1", float("nan"), float("inf"), -1, 0])
def test_unusable_index_factor_refused(stub, factor):
    stub.factor_value = factor
    with pytest.raises(ValueError, match="index factor"):
        _capex(money_year=2026)


@pytest.mark.parametrize("host", HOSTS)
def test_no_money_year_is_unchanged_and_imports_nothing(host, import_attempts):
    with_keyword = _capex(host, money_year=None)
    without = _capex(host)
    assert _capex_amounts(with_keyword) == _capex_amounts(without)
    assert with_keyword.basis == without.basis
    assert "2024 basis, not escalated; " in without.basis
    opex_kw = opex_estimator.estimate_opex(host, 100_000, 5, money_year=None)
    opex = opex_estimator.estimate_opex(host, 100_000, 5)
    assert (_opex_amounts(opex_kw), opex_kw.basis) == (_opex_amounts(opex), opex.basis)
    assert import_attempts == []


@pytest.mark.parametrize("year", [True, 2026.0, "2026"])
def test_non_integer_money_year_is_rejected_before_import(year, import_attempts):
    with pytest.raises(ValueError, match="integer year"):
        _capex(money_year=year)
    with pytest.raises(ValueError, match="integer year"):
        opex_estimator.estimate_opex(HostType.TLP, 100_000, 5, money_year=year)
    assert import_attempts == []


@pytest.mark.parametrize(
    "attr,error",
    [
        ("init_error", FileNotFoundError("no index file")),
        ("factor_error", ValueError("no usable index coverage")),
    ],
)
def test_index_errors_propagate(stub, attr, error):
    setattr(stub, attr, error)
    with pytest.raises(type(error)):
        _capex(money_year=2026)
    with pytest.raises(type(error)):
        opex_estimator.estimate_opex(HostType.TLP, 100_000, 5, money_year=2026)


def test_real_index_restates_capex_when_available():
    module = pytest.importorskip("worldenergydata.cost.calibration.index_adjustment")
    try:
        adjustment = module.IndexAdjustment()
    except FileNotFoundError:
        pytest.skip("worldenergydata public index file is not available")
    expected = adjustment.factor(2024, 2025)
    est = _capex(money_year=2025)
    assert est.base_usd_bn == round(4.0 * expected.factor, 3)
    assert f"via {expected.index_used}" in est.basis
