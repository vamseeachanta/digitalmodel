"""Ship-interaction and seakeeping inputs refused after the 20 Dec 2026 input sweep (#5364).

Each case in ``BAD`` returned a number, a zero or a pass on main for a NaN or a
negative input with no physical meaning (vessel and propeller lengths, aspect
ratio, interaction coefficient, keel clearance, berthing coefficient, mesh
refinement count, RAO deviation limit, wave spectral density, motion threshold,
peak period, wave frequency); each must now raise and name the input.
``VALID`` pins the results of valid inputs to the values main returned, so the
checks do not move a valid answer. Signed inputs (passing-ship stagger and
separation, sectional positions, velocities, rudder and berthing angles, wake
and thrust deduction fractions, polynomial coefficients, node coordinates,
temperatures in deg C, RAO amplitudes) are left alone; their rows are marked
harmless in ``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics import (
    fender_design as fd,
    propeller_rudder as pr,
    seakeeping as sk,
    wang_passing_ship as wps,
    wave_spectra as ws,
)
from digitalmodel.hydrodynamics.hull_library.analysis_setup import (
    HullAnalysisInput,
    setup_hull_analysis,
)
from digitalmodel.hydrodynamics.parametric_hull_analysis.forward_speed import (
    wave_number,
)
from digitalmodel.hydrodynamics.passing_ship import formulations as psf

NAN = math.nan

VESSEL = pr.VesselPropulsion(
    D=4.0, kt_coeffs=(0.45, -0.35, -0.1), t=0.2, w=0.3, C_rp=0.9
)
RUDDER = pr.RudderGeometry(area=20.0, aspect_ratio=1.5, x_R=50.0)
WANG = wps.WangVessel(length=200.0, midship_area=300.0)
SHIP = fd.Ship(displacement_t=50000.0, lbp_m=200.0, beam_m=32.0, draft_m=12.0)
S_WAVE = np.array([0.008, 0.125, 0.512, 1.0])
RAO = np.array([1.0, 1.0, 1.0, 1.0])


def _vessel(**overrides):
    args = dict(D=4.0, kt_coeffs=(0.45, -0.35, -0.1), t=0.2, w=0.3, C_rp=0.9)
    args.update(overrides)
    return pr.VesselPropulsion(**args)


def _hull(**overrides):
    args = dict(loa_m=200.0, beam_m=32.0, draft_m=12.0, mesh_refinement_levels=0)
    args.update(overrides)
    return HullAnalysisInput(**args)


BAD = {
    "s1_function": (lambda: psf.s1_function(10.0, -100.0), "L"),
    "s2_function": (lambda: psf.s2_function(10.0, -100.0), "L"),
    "ds1_dx": (lambda: psf.ds1_dx(10.0, -100.0), "L"),
    "ds2_dx": (lambda: psf.ds2_dx(10.0, -100.0), "L"),
    "f_kernel": (lambda: psf.f_kernel(10.0, 20.0, 0.0, 50.0, -100.0), "L1"),
    "g_kernel": (lambda: psf.g_kernel(10.0, 20.0, 0.0, 50.0, -100.0), "L1"),
    "wang_forces_scalar": (
        lambda: wps.wang_forces_scalar(NAN, 60.0, WANG, WANG, 5.0, 1025.0),
        "stagger",
    ),
    "actuator_disk_velocity R": (
        lambda: pr.actuator_disk_velocity(5.0, 2.0, 4.0, -4.55),
        "R",
    ),
    "actuator_disk_velocity V_A": (
        lambda: pr.actuator_disk_velocity(-5.0, 2.0, 4.0, 4.55),
        "V_A",
    ),
    "flat_plate_rudder_cl alpha": (
        lambda: pr.flat_plate_rudder_cl(NAN, 1.5),
        "alpha_deg",
    ),
    "flat_plate_rudder_cl aspect": (
        lambda: pr.flat_plate_rudder_cl(10.0, -1.5),
        "aspect_ratio",
    ),
    "soding_forces": (
        lambda: pr.soding_forces(5.0, 2.0, 20.0, _vessel(C_rp=-0.9), RUDDER),
        "C_rp",
    ),
    "berth_configuration": (
        lambda: fd.berth_configuration("closed", -0.1, 3.0, "vasco_costa"),
        "ukc_over_draft",
    ),
    "eccentricity_k2_numerator": (
        lambda: fd.eccentricity_k2_numerator(50.0, 60.0, NAN),
        "phi_deg",
    ),
    "ufc_f_cb": (lambda: fd.ufc_f_cb(SHIP, -0.3), "berthing_coefficient"),
    "ufc_f_cb nan": (lambda: fd.ufc_f_cb(SHIP, NAN), "berthing_coefficient"),
    "setup_hull_analysis levels nan": (
        lambda: setup_hull_analysis(_hull(mesh_refinement_levels=NAN)),
        "mesh_refinement_levels",
    ),
    "setup_hull_analysis levels negative": (
        lambda: setup_hull_analysis(_hull(mesh_refinement_levels=-1)),
        "mesh_refinement_levels",
    ),
    "setup_hull_analysis deviation nan": (
        lambda: setup_hull_analysis(_hull(), max_rao_scale_deviation=NAN),
        "max_rao_scale_deviation",
    ),
    "setup_hull_analysis deviation negative": (
        lambda: setup_hull_analysis(_hull(), max_rao_scale_deviation=-0.05),
        "max_rao_scale_deviation",
    ),
    "compute_response_spectrum": (
        lambda: sk.compute_response_spectrum(RAO, np.array([0.008, -0.125, 0.5, 1.0])),
        "wave_spectrum",
    ),
    "compute_response_spectrum nan": (
        lambda: sk.compute_response_spectrum(np.array([1.0, NAN, 1.0, 1.0]), S_WAVE),
        "rao_amplitudes",
    ),
    "motion_exceedance": (lambda: sk.motion_exceedance(1.0, -1.0), "threshold"),
    "motion_exceedance m0 nan": (lambda: sk.motion_exceedance(NAN, 1.0), "m0"),
    "default_frequency_grid": (lambda: ws.default_frequency_grid(-10.0), "tp"),
    "default_frequency_grid nan": (lambda: ws.default_frequency_grid(NAN), "tp"),
    "wave_number": (lambda: wave_number(np.array([-0.5, 1.0])), "omega"),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_refused(name):
    call, match = BAD[name]
    with pytest.raises(ValueError, match=match):
        call()


VALID = {
    "s1_function": (lambda: psf.s1_function(10.0, 100.0), 0.96),
    "s2_function": (lambda: psf.s2_function(10.0, 100.0), 0.192),
    "ds1_dx": (lambda: psf.ds1_dx(10.0, 100.0), -0.008),
    "ds2_dx": (lambda: psf.ds2_dx(10.0, 100.0), 0.017599999999999998),
    "f_kernel": (lambda: psf.f_kernel(10.0, 20.0, 0.0, 50.0, 100.0), 4.8274740957091456e-08),
    "g_kernel": (lambda: psf.g_kernel(10.0, 20.0, 5.0, 50.0, 100.0, 120.0), -3.502881197658928e-09),
    "wang_forces_scalar": (
        lambda: wps.wang_forces_scalar(-50.0, 60.0, WANG, WANG, 5.0, 1025.0),
        (-71550.56829237551, 142403.68893809643, -10419909.143300908),
    ),
    "actuator_disk_velocity": (lambda: pr.actuator_disk_velocity(5.0, 2.0, 4.0, 4.55), 8.038478838516223),
    "actuator_disk_velocity upstream": (
        lambda: pr.actuator_disk_velocity(5.0, 2.0, -4.0, 4.55),
        5.6217751993281615,
    ),
    "actuator_disk_velocity braking": (
        lambda: pr.actuator_disk_velocity(5.0, -0.5, 4.0, 4.55),
        5.0,
    ),
    "flat_plate_rudder_cl": (lambda: pr.flat_plate_rudder_cl(-10.0, 1.5), -0.4699811619566361),
    "soding_forces": (
        lambda: pr.soding_forces(5.0, 2.0, -20.0, VESSEL, RUDDER).F_sway,
        107877.5546677186,
    ),
    "berth_configuration": (
        lambda: fd.berth_configuration("closed", 0.1, -3.0, "vasco_costa").value,
        0.9,
    ),
    "eccentricity_k2_numerator": (
        lambda: fd.eccentricity_k2_numerator(50.0, 60.0, -30.0),
        0.7172131147540983,
    ),
    "ufc_f_cb": (lambda: fd.ufc_f_cb(SHIP, 0.3), 0.3),
    "setup_hull_analysis": (
        lambda: setup_hull_analysis(_hull(), max_rao_scale_deviation=0.0).similarity_score,
        0.6879906064631305,
    ),
    "compute_response_spectrum": (
        lambda: sk.compute_response_spectrum(-RAO, S_WAVE),
        [0.008, 0.125, 0.512, 1.0],
    ),
    "motion_exceedance": (lambda: sk.motion_exceedance(1.0, 1.0), 0.6065306597126334),
    "default_frequency_grid": (lambda: ws.default_frequency_grid(10.0), (9.42477796076938, 200)),
    "wave_number": (lambda: wave_number(np.array([0.0, 0.5, 1.0]), 20.0), [1e-12, 0.03902602170475524, 0.10503600867145914]),
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    call, expected = VALID[name]
    assert call() == pytest.approx(expected, rel=1e-12, abs=1e-12)
