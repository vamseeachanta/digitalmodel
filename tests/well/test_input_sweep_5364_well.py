"""well inputs refused after the 20 Dec 2026 input sweep (#5364, PRO-62).

Each case in ``BAD`` returned a number for a NaN or a negative input with no
physical meaning on main; each must now raise and name the input. ``VALID``
pins valid results to the values main returned. Signed inputs (stresses,
azimuths, velocities, extra tension) are left alone.
"""

from __future__ import annotations

import importlib
import math

import pytest

from digitalmodel.well.drilling import pore_pressure
from digitalmodel.well.tubulars import casing_design, design_envelope, tubing_design

# The package exports a function named sucker_rod; import the module itself.
sucker_rod = importlib.import_module("digitalmodel.well.tubulars.sucker_rod")

NAN = math.nan

BAD = {
    "bowers_pore_pressure": (
        lambda: pore_pressure.bowers_pore_pressure(
            overburden_emw_ppg=19.0,
            tvd_ft=10000.0,
            velocity_ft_s=9000.0,
            v0_ft_s=-5000.0,
        ),
        "v0_ft_s",
    ),
    "eaton_pore_pressure": (
        lambda: pore_pressure.eaton_pore_pressure(
            overburden_emw_ppg=19.0,
            normal_pressure_emw_ppg=-8.6,
            observed=1.0,
            normal=2.0,
        ),
        "normal_pressure_emw_ppg",
    ),
    "axial_load_profile": (
        lambda: casing_design.axial_load_profile(47.0, -10000.0, 10.0),
        "td_ft",
    ),
    "buoyancy_factor": (lambda: casing_design.buoyancy_factor(-10.0), "mud_ppg"),
    "burst_external_profile": (
        lambda: casing_design.burst_external_profile(
            10.0, 5000.0, 6000.0, 10000.0, mix_water_ppg=-8.4
        ),
        "mix_water_ppg",
    ),
    "collapse_pressure_under_tension": (
        lambda: casing_design.collapse_pressure_under_tension(
            NAN, 0.545, 80000.0, 90000.0
        ),
        "od_in",
    ),
    "fluid_column_profile": (
        lambda: casing_design.fluid_column_profile(-10.0, 10000.0),
        "density_ppg",
    ),
    "h2s_partial_pressure_psia": (
        lambda: casing_design.h2s_partial_pressure_psia(-100.0, 5000.0),
        "h2s_ppm",
    ),
    "injection_internal_profile": (
        lambda: casing_design.injection_internal_profile(-500.0, 10.0, 10000.0),
        "surface_pressure_psi",
    ),
    "reduced_yield_under_tension": (
        lambda: casing_design.reduced_yield_under_tension(-80000.0, 20000.0),
        "min_yield_psi",
    ),
    "shut_in_tubing_pressure": (
        lambda: casing_design.shut_in_tubing_pressure(8000.0, 10000.0, -0.1),
        "gas_gradient_psi_ft",
    ),
    "sour_service_screen": (
        lambda: casing_design.sour_service_screen(100.0, -5000.0),
        "total_pressure_psia",
    ),
    "tubing_leak_internal_profile": (
        lambda: casing_design.tubing_leak_internal_profile(
            8000.0, 10000.0, -9.0, 10000.0
        ),
        "density_ppg",
    ),
    "compute_hoop_stress": (
        lambda: design_envelope.compute_hoop_stress(5000.0, 9.625, -8.535),
        "id_in",
    ),
    "modified_goodman_allowable": (
        lambda: sucker_rod.modified_goodman_allowable(115000.0, 10000.0, -0.9),
        "service_factor",
    ),
    "rod_area": (lambda: sucker_rod.rod_area(-0.875), "nominal_in"),
    "packer_fluid_annulus_profile": (
        lambda: tubing_design.packer_fluid_annulus_profile(9.0, 10000.0, -100.0),
        "surface_pressure_psi",
    ),
    "shut_in_tubing_profile": (
        lambda: tubing_design.shut_in_tubing_profile(-3000.0, 10000.0),
        "sitp_psi",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_is_refused(name):
    call, input_name = BAD[name]
    with pytest.raises(ValueError, match=input_name):
        call()


VALID = {
    "buoyancy_factor": lambda: casing_design.buoyancy_factor(10.0),
    "fluid_column_profile_air": lambda: (
        casing_design.fluid_column_profile(0.0, 10000.0).pressures_psi
    ),
    "shut_in_tubing_pressure": lambda: casing_design.shut_in_tubing_pressure(
        8000.0, 10000.0
    ),
    "reduced_yield_compression": lambda: casing_design.reduced_yield_under_tension(
        80000.0, -20000.0
    ),
    "compute_hoop_stress_signed": lambda: design_envelope.compute_hoop_stress(
        -5000.0, 9.625, 8.535
    ),
    "modified_goodman_allowable_signed": lambda: sucker_rod.modified_goodman_allowable(
        115000.0, -2000.0
    ),
    "h2s_partial_pressure_psia": lambda: casing_design.h2s_partial_pressure_psia(
        100.0, 5000.0
    ),
}

# Values main returned for the VALID inputs.
EXPECTED = {
    "buoyancy_factor": 0.8470948012232415,
    "compute_hoop_stress_signed": -41651.37614678899,
    "fluid_column_profile_air": (0.0, 0.0),
    "h2s_partial_pressure_psia": 0.5,
    "modified_goodman_allowable_signed": 27625.0,
    "reduced_yield_compression": 80000.0,
    "shut_in_tubing_pressure": 7000.0,
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    assert VALID[name]() == pytest.approx(EXPECTED[name], rel=1e-12, abs=1e-12)
