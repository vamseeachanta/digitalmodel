"""#2746 items 5 and 12: capacity load case and mudmat sliding fail closed.

Item 5: the pile and anchor atlases predict ultimate capacity, so the query
needs the factor of safety; a default of 1.0 reported half the factored
utilisation at a required factor of 2.0. Item 12: a zero sliding capacity under
a 200 kN horizontal load read as sliding utilisation 0.0, a pass.
"""

from __future__ import annotations

import datetime
import math
from types import SimpleNamespace

import numpy as np
import pandas as pd
import pytest

from digitalmodel.parametric import generate, query
from digitalmodel.parametric.atlas import Atlas, Axis

MEASURED = {"metric": "max_rel_error", "max_rel_error": 0.0, "threshold": 0.05,
            "passes": True, "n_holdout": 8}


def _capacity_atlas():
    """Capacity 1000 kN at x = 0 and 2000 kN at x = 1; x = 0.5 gives 1500 kN."""
    return Atlas(
        basename="synthetic_capacity", atlas_id="0123456789ad", physics="linear",
        response="capacity_kN", axes=[Axis(name="x", grid=[0.0, 1.0])],
        grid=pd.DataFrame({"x": [0.0, 1.0], "capacity_kN": [1000.0, 2000.0]}),
        validation=dict(MEASURED), provenance={"kind": "computed"},
    )


def test_missing_factor_of_safety_is_refused():
    with pytest.raises(ValueError, match="factor_of_safety"):
        query._handle_capacity_demand(_capacity_atlas(), {"x": 0.5, "demand_kN": 600.0})


def test_factor_of_safety_two_is_applied_and_echoed():
    # 600 kN x 2.0 / 1500 kN = 0.8 (by hand).
    r = query._handle_capacity_demand(
        _capacity_atlas(), {"x": 0.5, "demand_kN": 600.0, "factor_of_safety": 2.0})
    assert r["factor_of_safety"] == 2.0
    assert r["demand_kN"] == 600.0
    assert r["value"] == pytest.approx(600.0 * 2.0 / 1500.0, rel=1e-9)
    assert r["screening_status"] == "pass"


def test_numpy_integer_inputs_are_accepted():
    # 600 x 2 / 1500 = 0.8 with int32 demand and int64 factor.
    r = query._handle_capacity_demand(
        _capacity_atlas(),
        {"x": 0.5, "demand_kN": np.int32(600), "factor_of_safety": np.int64(2)})
    assert r["value"] == pytest.approx(0.8, rel=1e-9)
    assert type(r["factor_of_safety"]) is float


_BAD = [True, np.bool_(True), math.nan, math.inf, None, "2.0", "7e-324", 2 + 0j,
        np.ma.masked, datetime.timedelta(1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("bad", _BAD, ids=repr)
def test_malformed_factor_of_safety_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="factor_of_safety"):
        query._handle_capacity_demand(
            _capacity_atlas(), {"x": 0.5, "demand_kN": 600.0, "factor_of_safety": bad})


@pytest.mark.parametrize("bad", _BAD + [-1.0], ids=repr)
def test_malformed_demand_is_refused(bad):
    with pytest.raises((TypeError, ValueError), match="demand_kN"):
        query._handle_capacity_demand(
            _capacity_atlas(), {"x": 0.5, "demand_kN": bad, "factor_of_safety": 2.0})


@pytest.mark.parametrize("fos", [0.0, -2.0, 0.5])
def test_factor_of_safety_below_one_is_refused(fos):
    with pytest.raises(ValueError, match="factor_of_safety"):
        query._handle_capacity_demand(
            _capacity_atlas(), {"x": 0.5, "demand_kN": 600.0, "factor_of_safety": fos})


def test_missing_demand_is_refused():
    with pytest.raises(ValueError, match="demand_kN"):
        query._handle_capacity_demand(_capacity_atlas(), {"x": 0.5, "factor_of_safety": 2.0})


def _stub_mudmat(monkeypatch, vertical, sliding):
    import digitalmodel.geotechnical.mudmat as mudmat

    monkeypatch.setattr(
        mudmat, "mudmat_bearing_capacity",
        lambda **_: SimpleNamespace(vertical_capacity_kn=vertical, sliding_capacity_kn=sliding))


@pytest.mark.parametrize("sliding", [0.0, -5.0])
def test_mudmat_zero_sliding_capacity_is_infinite_utilisation(monkeypatch, sliding):
    _stub_mudmat(monkeypatch, vertical=1.0e6, sliding=sliding)
    point = {"vertical_load_kN": 100.0, "undrained_shear_strength_kpa": 20.0}
    assert generate._mudmat_bearing_utilisation(point) == math.inf


def test_mudmat_positive_sliding_capacity_unchanged(monkeypatch):
    # applied H 200 kN against 800 kN / 2.0 = 400 kN allowable -> 0.5 (by hand);
    # bearing 100 kN against 1e6 / 2.0 is far smaller.
    _stub_mudmat(monkeypatch, vertical=1.0e6, sliding=800.0)
    point = {"vertical_load_kN": 100.0, "undrained_shear_strength_kpa": 20.0}
    assert generate._mudmat_bearing_utilisation(point) == pytest.approx(0.5, rel=1e-12)
