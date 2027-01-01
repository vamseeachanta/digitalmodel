# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.

"""cold_plate refuses inputs that gave complex, negative or non-finite results (#7116, F12)."""

import math

import pytest

from digitalmodel.thermal import cold_plate as cp


@pytest.mark.parametrize("fn", [cp.fre_rect, cp.k_inf_rect, cp.nu_h1_rect])
@pytest.mark.parametrize("alpha", [0.0, -0.5, math.nan, math.inf, True, "0.2"])
def test_channel_fits_refuse_invalid_aspect_ratio(fn, alpha):
    with pytest.raises(ValueError):
        fn(alpha)


def test_channel_fits_keep_reciprocal_aspect_ratio():
    assert cp.fre_rect(5.0) == cp.fre_rect(0.2)
    assert cp.nu_h1_rect(5.0) == cp.nu_h1_rect(0.2)


def test_spreading_refuses_source_larger_than_plate():
    # Before the fix: (1 - eps) ** 1.5 of a negative number gave a complex resistance.
    with pytest.raises(ValueError, match="source radius"):
        cp.spreading_resistance(0.03, 0.02, 0.002, 390.0, 1e4)


@pytest.mark.parametrize("args", [
    (0.01, 0.02, 0.002, 390.0, 0.0),       # h = 0 divided by zero
    (0.01, 0.02, 0.002, -390.0, 1e4),      # negative conductivity
    (0.01, 0.02, -0.002, 390.0, 1e4),      # negative thickness
    (0.0, 0.02, 0.002, 390.0, 1e4),        # zero source
    (0.01, 0.02, 0.002, 390.0, math.nan),
    (0.01, 0.02, 0.002, True, 1e4),
])
def test_spreading_refuses_non_physical_inputs(args):
    with pytest.raises(ValueError):
        cp.spreading_resistance(*args)


def test_spreading_equal_radii_has_no_spreading():
    avg, mx = cp.spreading_resistance(0.02, 0.02, 0.002, 390.0, 1e4)
    assert avg == 0.0 and mx == 0.0


@pytest.mark.parametrize("kwargs", [
    {"n_channels": 0},                       # ZeroDivisionError before the fix
    {"n_channels": True},
    {"flow_lpm": 0.0},
    {"flow_lpm": -1.5},                      # negative flow gave a finite junction temperature
    {"power_w": -700.0},
    {"power_w": math.inf},
    {"channel_w": 0.0},
    {"k_cu": math.nan},
    {"die_l": 60e-3},                        # die longer than the 50 mm plate
    {"water": {"rho": 995.0, "cp": 4178.0, "mu": 0.0, "k": 0.62}},
    {"water": {"rho": 995.0, "cp": 4178.0, "k": 0.62}},
])
def test_cold_plate_refuses_invalid_inputs(kwargs):
    with pytest.raises(ValueError):
        cp.ColdPlate(**kwargs).network()


def test_default_cold_plate_still_builds():
    s = cp.ColdPlate().network()["summary"]
    assert all(math.isfinite(v) for v in s.values())


def test_huge_integer_is_value_error():
    with pytest.raises(ValueError, match="too large for a float"):
        cp.ColdPlate(power_w=10**400).network()
