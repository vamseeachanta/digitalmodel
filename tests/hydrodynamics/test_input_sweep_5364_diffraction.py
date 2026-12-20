"""Hydrodynamics inputs refused after the 20 Dec 2026 input sweep (#5364), group C.

Each case in ``BAD`` returned a number on main for a NaN or a negative input
with no physical meaning (frequencies, periods, densities, masses, thread and
core counts, a normalisation floor); each must now raise and name the input.
``VALID`` pins the results of valid inputs to the values main returned, so the
checks do not move a valid answer. Signed inputs (section positions, headings,
phases, gauge pressures, signed added-mass, damping and inertia-tensor entries,
comparator values) are left alone; their rows are marked harmless in
``docs/audits/input-sweep-2026-12-20.csv``.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.hydrodynamics.bemrosetta.validators import causality_checker as cc
from digitalmodel.hydrodynamics.diffraction import diffraction_units as du
from digitalmodel.hydrodynamics.diffraction import long_wave_limits as lw
from digitalmodel.hydrodynamics.diffraction import orcawave_runner as ow
from digitalmodel.hydrostatics import fluid_column as fc

NAN = math.nan

W = np.linspace(0.2, 2.0, 12)
B = W**2 * np.exp(-W)
A = 1.0 + np.cos(W)
W_NEG = np.r_[-0.1, W[1:]]


BAD = {
    "kramers_kronig_added_mass frequencies negative": (
        lambda: cc.kramers_kronig_added_mass(W_NEG, B),
        "frequencies",
    ),
    "kramers_kronig_added_mass frequencies NaN": (
        lambda: cc.kramers_kronig_added_mass(np.r_[NAN, W[1:]], B),
        "frequencies",
    ),
    "kramers_kronig_added_mass damping NaN": (
        lambda: cc.kramers_kronig_added_mass(W, np.r_[NAN, B[1:]]),
        "damping",
    ),
    "kramers_kronig_error scale NaN": (
        lambda: cc.kramers_kronig_error(W, A, B, NAN),
        "scale",
    ),
    "kramers_kronig_error scale negative": (
        lambda: cc.kramers_kronig_error(W, A, B, -1.0),
        "scale",
    ),
    "kg_to_tonnes negative": (lambda: du.kg_to_tonnes(-1.0), "v"),
    "kg_to_tonnes NaN": (lambda: du.kg_to_tonnes(NAN), "v"),
    "density_kg_m3_to_t_m3 negative": (lambda: du.density_kg_m3_to_t_m3(-1025.0), "density"),
    "density_t_m3_to_kg_m3 negative": (lambda: du.density_t_m3_to_kg_m3(-1.025), "density"),
    "density_t_m3_to_kg_m3 NaN array": (
        lambda: du.density_t_m3_to_kg_m3(np.array([1.0, NAN])),
        "density",
    ),
    "hz_to_rad_per_s negative": (lambda: du.hz_to_rad_per_s(-1.0), "frequency"),
    "rad_per_s_to_period_s negative": (
        lambda: du.rad_per_s_to_period_s(np.array([0.5, -0.6283])),
        "angular frequency",
    ),
    "period_s_to_rad_per_s negative": (lambda: du.period_s_to_rad_per_s(-1.0), "period"),
    "period_s_to_rad_per_s NaN": (lambda: du.period_s_to_rad_per_s(NAN), "period"),
    "dynamic_amplification omega negative": (
        lambda: lw.dynamic_amplification(-0.5, 1.0),
        "omega",
    ),
    "dynamic_amplification omega NaN": (lambda: lw.dynamic_amplification(NAN, 1.0), "omega"),
    "dynamic_amplification natural_frequency negative": (
        lambda: lw.dynamic_amplification(0.5, -1.0),
        "natural_frequency",
    ),
    "default_thread_count cpu_count negative": (
        lambda: ow.default_thread_count(-4),
        "cpu_count",
    ),
    "resolve_thread_count explicit negative": (
        lambda: ow.resolve_thread_count(-8),
        "explicit",
    ),
    "resolve_thread_count explicit NaN": (lambda: ow.resolve_thread_count(NAN), "explicit"),
    "ppg_to_kg_m3 negative": (lambda: fc.ppg_to_kg_m3(-18.0), "density_ppg"),
    "ppg_to_kg_m3 NaN": (lambda: fc.ppg_to_kg_m3(NAN), "density_ppg"),
    # Already refused on main; kept so the refusal stays.
    "hydrostatic_pressure density negative": (
        lambda: fc.hydrostatic_pressure(-1025.0, 10.0),
        "density",
    ),
    "hydrostatic_pressure height negative": (
        lambda: fc.hydrostatic_pressure(1025.0, -10.0),
        "height",
    ),
    "hydrostatic_pressure gravity negative": (
        lambda: fc.hydrostatic_pressure(1025.0, 10.0, -9.81),
        "gravity",
    ),
}


@pytest.mark.parametrize("name", sorted(BAD))
def test_bad_input_refused(name):
    call, match = BAD[name]
    with pytest.raises(ValueError, match=match):
        call()


VALID = {
    "kramers_kronig_added_mass": (
        lambda: cc.kramers_kronig_added_mass(W, B)[0],
        0.45723931813012336,
    ),
    "kramers_kronig_error": (
        lambda: cc.kramers_kronig_error(W, A, B, 0.5),
        0.37013312894120753,
    ),
    "kramers_kronig_error default scale": (
        lambda: cc.kramers_kronig_error(W, A, B),
        0.37013312894120753,
    ),
    "kg_to_tonnes": (lambda: du.kg_to_tonnes(1000.0), 1.0),
    "density_kg_m3_to_t_m3": (lambda: du.density_kg_m3_to_t_m3(1025.0), 1.025),
    "density_t_m3_to_kg_m3": (lambda: du.density_t_m3_to_kg_m3(1.025), 1025.0),
    "hz_to_rad_per_s": (lambda: du.hz_to_rad_per_s(1.0), 2.0 * math.pi),
    "rad_per_s_to_period_s": (lambda: du.rad_per_s_to_period_s(0.6283), 10.00029493423458),
    "period_s_to_rad_per_s": (lambda: du.period_s_to_rad_per_s(1.0), 2.0 * math.pi),
    "period_s_to_rad_per_s inf": (lambda: du.period_s_to_rad_per_s(math.inf), 0.0),
    "dynamic_amplification": (lambda: lw.dynamic_amplification(0.5, 1.0), 1.3333333333333333),
    "dynamic_amplification zero omega": (lambda: lw.dynamic_amplification(0.0, 1.0), 1.0),
    "default_thread_count": (lambda: ow.default_thread_count(64), 57),
    "default_thread_count one core": (lambda: ow.default_thread_count(1), 1),
    "resolve_thread_count": (lambda: ow.resolve_thread_count(8), 8),
    "ppg_to_kg_m3": (lambda: fc.ppg_to_kg_m3(18.0), 2156.875679303496),
    "hydrostatic_pressure": (lambda: fc.hydrostatic_pressure(1025.0, 10.0), 100552.5),
}


@pytest.mark.parametrize("name", sorted(VALID))
def test_valid_result_unchanged(name):
    call, expected = VALID[name]
    assert call() == pytest.approx(expected, rel=1e-12, abs=1e-12)


def test_signed_inputs_still_accepted():
    """Signed quantities stay valid: products of inertia, signed added mass, phases."""
    assert du.inertia_kg_m2_to_t_m2(-5000.0) == pytest.approx(-5.0)
    assert du.tonnes_to_kg(np.array([-1.0, 2.0])) == pytest.approx([-1000.0, 2000.0])
    assert du.degrees_to_radians(-180.0) == pytest.approx(-math.pi)
    assert fc.psi_to_pa(-1.0) == pytest.approx(-fc.PSI_TO_PA)
    # The indicator must still flag sign-reversed damping instead of refusing it.
    assert cc.kramers_kronig_error(W, A, -B) > 0.0
