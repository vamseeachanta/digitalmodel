"""Issue #6299: estimate_capex, estimate_opex and shipping_cost_per_mmbtu refuses NaN, infinite or zero inputs.

A NumPy integer input must still give the Python-number answer.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.economics import lng_export_economics as ee
from digitalmodel.field_development.capex_estimator import estimate_capex
from digitalmodel.field_development.concept_selection import HostType
from digitalmodel.field_development.lng_train_energy import Cited
from digitalmodel.field_development.opex_estimator import estimate_opex

NAN, INF = math.nan, math.inf


# --- estimate_capex --------------------------------------------------------

@pytest.mark.parametrize("bad", [NAN, INF])
def test_capex_refuses_non_finite_water_depth(bad):
    with pytest.raises(ValueError, match="water_depth"):
        estimate_capex(HostType.SPAR, 100_000, bad)


@pytest.mark.parametrize("bad", [NAN, INF])
def test_capex_refuses_non_finite_capacity(bad):
    with pytest.raises(ValueError, match="production_capacity_bopd"):
        estimate_capex(HostType.SPAR, bad, 1500.0)


def test_capex_refuses_nan_tieback_distance():
    with pytest.raises(ValueError, match="tieback_distance_km"):
        estimate_capex(HostType.SUBSEA_TIEBACK, 20_000, 1000.0, NAN)


def test_capex_numpy_integers_match_python_numbers():
    ref = estimate_capex(HostType.SPAR, 100_000, 2000)
    got = estimate_capex(HostType.SPAR, np.int32(100_000), np.int64(2000))
    assert got.base_usd_bn == ref.base_usd_bn


# --- estimate_opex ---------------------------------------------------------

def test_opex_refuses_nan_capacity():
    with pytest.raises(ValueError, match="production_capacity_bopd"):
        estimate_opex(HostType.TLP, NAN, 5)


def test_opex_refuses_nan_field_age():
    with pytest.raises(ValueError, match="field_age_years"):
        estimate_opex(HostType.TLP, 100_000, NAN)


def test_opex_numpy_integers_match_python_numbers():
    ref = estimate_opex(HostType.TLP, 100_000, 5)
    got = estimate_opex(HostType.TLP, np.int32(100_000), np.int64(5))
    assert got.base_usd_mm_per_yr == ref.base_usd_mm_per_yr
    assert got.opex_per_bbl_usd == ref.opex_per_bbl_usd


# --- shipping_cost_per_mmbtu -----------------------------------------------

def _s(v):
    return Cited(v, "synthetic")


def _ship(**over):
    kw = dict(loaded_mmbtu=3e6, charter_usd_per_day=_s(100_000), one_way_days=_s(15),
              boil_off_per_day=_s(0.001), port_and_canal_usd=0.0, fob_usd_per_mmbtu=5.0)
    kw.update(over)
    return ee.shipping_cost_per_mmbtu(**kw)


@pytest.mark.parametrize("bad", [0.0, NAN, -1.0])
def test_shipping_refuses_bad_loaded_mmbtu(bad):
    with pytest.raises(ValueError, match="loaded_mmbtu"):
        _ship(loaded_mmbtu=bad)


@pytest.mark.parametrize("name", ["port_and_canal_usd", "fob_usd_per_mmbtu"])
def test_shipping_refuses_nan_costs(name):
    with pytest.raises(ValueError, match=name):
        _ship(**{name: NAN})


def test_shipping_numpy_integer_cargo_matches_python_number():
    assert _ship(loaded_mmbtu=np.int64(3_000_000)) == _ship(loaded_mmbtu=3_000_000)
