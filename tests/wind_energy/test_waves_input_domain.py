"""Input domain of waves.morison_pile_load (issue #6376)."""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.wind_energy import waves

BASE = {"height_m": 10.0, "period_s": 12.0, "depth_m": 30.0, "diameter_m": 8.0}


@pytest.mark.parametrize("name", ["height_m", "period_s", "depth_m", "diameter_m"])
@pytest.mark.parametrize("bad", [math.nan, math.inf, 0.0, -1.0, True, np.bool_(True), None, "10"])
def test_wave_and_pile_inputs_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        waves.morison_pile_load(**{**BASE, name: bad})


@pytest.mark.parametrize("name", ["cd", "cm"])
@pytest.mark.parametrize("bad", [math.nan, -1.0, True, None])
def test_coefficients_refused(name, bad):
    with pytest.raises(ValueError, match=name):
        waves.morison_pile_load(**BASE, **{name: bad})


@pytest.mark.parametrize("bad", [math.nan, 0.0, -1025.0, False])
def test_density_refused(bad):
    with pytest.raises(ValueError, match="rho"):
        waves.morison_pile_load(**BASE, rho=bad)


@pytest.mark.parametrize("kw", [{"n_z": 1}, {"n_phase": 0}, {"n_z": 2.5}, {"n_phase": True}])
def test_grid_sizes_refused(kw):
    with pytest.raises(ValueError, match="n_"):
        waves.morison_pile_load(**BASE, **kw)


def test_unknown_stretching_refused():
    with pytest.raises(ValueError, match="stretching"):
        waves.morison_pile_load(**BASE, stretching="Wheeler")


@pytest.mark.parametrize("stretching", ["wheeler", "none"])
def test_height_at_twice_depth_refused(stretching):
    # H 20 m, d 10 m: the Wheeler map divides by d + eta = 0 at the trough.
    with pytest.raises(ValueError, match="height_m"):
        waves.morison_pile_load(20.0, 10.0, 10.0, 2.0, stretching=stretching)


def test_breaking_wave_flagged():
    # 0.78 * 10 m = 7.8 m; H 9 m is above the depth-limited breaking height.
    r = waves.morison_pile_load(9.0, 10.0, 10.0, 2.0)
    assert r["exceeds_breaking_limit"] is True
    assert r["breaking_height_m"] == pytest.approx(7.8)
    assert all(math.isfinite(r[k]) for k in ("base_shear_kn", "mudline_moment_knm"))


def test_wave_below_breaking_not_flagged():
    r = waves.morison_pile_load(**BASE)
    assert r["exceeds_breaking_limit"] is False


def test_coefficients_zero_allowed():
    r = waves.morison_pile_load(**BASE, cd=0.0, cm=0.0)
    assert r["base_shear_kn"] == 0.0


def test_numpy_scalars_accepted_and_match_floats():
    a = waves.morison_pile_load(**BASE)
    b = waves.morison_pile_load(np.int32(10), np.float32(12.0), np.int64(30), np.int32(8),
                                cd=np.int32(1), cm=np.float64(2.0), n_z=np.int32(80))
    assert b["base_shear_kn"] == pytest.approx(a["base_shear_kn"], rel=1e-12)
    assert type(b["wave_height_m"]) is float
