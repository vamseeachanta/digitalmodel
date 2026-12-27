"""Issue #6279: the OPEX basis string matches the table; no unused tieback band."""

from __future__ import annotations

import math
import re

import numpy as np
import pytest

from digitalmodel.field_development import capex_estimator, opex_estimator
from digitalmodel.field_development.capex_estimator import HostType, estimate_capex
from digitalmodel.field_development.opex_estimator import estimate_opex


def _stated_range(basis: str) -> tuple[float, float]:
    match = re.search(r"\$(\d+\.\d\d)-(\d+\.\d\d)/bbl", basis)
    assert match, f"no $/bbl range in basis: {basis!r}"
    return float(match.group(1)), float(match.group(2))


def _table_per_bbl() -> list[float]:
    return [
        base * 1_000_000 / (opex_estimator._REF_CAPACITY_BOPD * 365.0)
        for (_lo, base, _hi) in opex_estimator._BASE_OPEX_MM_YR.values()
    ]


def test_basis_range_is_the_table_range_not_15_to_50():
    basis = estimate_opex(HostType.TLP, 100_000, 5).basis
    assert "15-50" not in basis
    lo, hi = _stated_range(basis)
    table = _table_per_bbl()
    assert lo == pytest.approx(min(table), abs=0.005)
    assert hi == pytest.approx(max(table), abs=0.005)
    assert "not sourced" in basis


@pytest.mark.parametrize("host", list(HostType))
def test_every_host_reference_per_bbl_lies_in_stated_range(host):
    est = estimate_opex(host, 100_000, 5)
    lo, hi = _stated_range(est.basis)
    assert lo <= est.opex_per_bbl_usd <= hi


def test_basis_range_is_the_same_for_numpy_integer_inputs():
    plain = estimate_opex(HostType.FPSO, 100_000, 25)
    numpy_in = estimate_opex(HostType.FPSO, np.int32(100_000), np.int32(25))
    assert _stated_range(numpy_in.basis) == _stated_range(plain.basis)
    assert numpy_in.opex_per_bbl_usd == plain.opex_per_bbl_usd


def test_nan_capacity_is_not_silently_given_a_basis():
    # NaN fails the "> 0" check only by accident of comparison rules; the
    # estimator must not report a finite $/bbl for it.
    try:
        est = estimate_opex(HostType.TLP, float("nan"), 5)
    except ValueError:
        return
    assert math.isnan(est.opex_per_bbl_usd)


def test_unused_mid_tieback_band_is_gone():
    assert not hasattr(capex_estimator, "_TIEBACK_MID")


@pytest.mark.parametrize("distance_km", [10.0, 15.0, 20.0, np.int32(15)])
def test_10_to_20_km_interpolates_near_to_far(distance_km):
    near, far = capex_estimator._TIEBACK_NEAR, capex_estimator._TIEBACK_FAR
    frac = (float(distance_km) - 10.0) / 10.0
    expected = tuple(n + frac * (f - n) for n, f in zip(near, far))
    est = estimate_capex(HostType.SUBSEA_TIEBACK, 100_000, 1500.0,
                         tieback_distance_km=distance_km)
    got = (est.low_usd_bn, est.base_usd_bn, est.high_usd_bn)
    assert got == pytest.approx(expected, abs=1e-3)


def test_module_docstring_states_the_basis_range_not_15_to_50():
    # PR #6324 r2: the module docstring must say what the basis string says.
    doc = opex_estimator.__doc__
    assert "15-50" not in doc
    lo, hi = _stated_range(estimate_opex(HostType.TLP, 100_000, 5).basis)
    assert f"${lo:.2f}-{hi:.2f}/bbl" in doc
