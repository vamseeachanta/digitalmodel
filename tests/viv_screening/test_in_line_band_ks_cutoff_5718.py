"""Steady-current in-line lock-in band and its stability-parameter cutoff (#5718).

Comparator: the clause, not the code. DNV-RP-C205 (October 2010) Sec. 9.6.3.2,
p. 94: pure in-line lock-in in steady current may occur for 1.0 <= V_R <= 4.5 with
K_S <= 1.8. Sec. 9.7.3.3, p. 97 (waves, KC > 40): 1 < V_R < 3.5 with K_S < 1.8.
Sec. 9.1.8: K_S = 2 m_e (2 pi zeta) / (rho D^2) = pi^2 m* zeta.
The values below are typed from the clause so that removing a production gate fails
these tests.
"""

import math
from types import SimpleNamespace

import pytest

from digitalmodel import viv_lock_in_bands as bands
from digitalmodel.orcaflex.viv_screening import VIVScreeningInput
from digitalmodel.viv_screening import workflow

KS_LIMIT = 1.8  # Sec. 9.6.3.2
ABOVE = math.nextafter(KS_LIMIT, 2.0)
LOW_KS = 0.1


def test_exported_bands_match_the_clauses():
    assert bands.IL_LOCK_IN_VR == (1.0, 4.5)  # Sec. 9.6.3.2, inclusive, steady current
    assert bands.IL_LOCK_IN_KS_MAX == KS_LIMIT
    assert bands.IL_LOCK_IN_VR_WAVE_KC_GT_40 == (1.0, 3.5)  # Sec. 9.7.3.3, strict limits


def _check(vr, mass_ratio, damping_ratio):
    """check_reduced_velocity at V_R = vr: D = 1 m, f_n = 1 Hz, so V_R = U."""
    viv = VIVScreeningInput(
        outer_diameter=1.0, current_speed=vr, mass_ratio=mass_ratio,
        damping_ratio=damping_ratio,
    )
    return viv, viv.check_reduced_velocity(1.0)["in_line_lock_in"]


def test_stability_parameter_is_pi_squared_m_star_zeta():
    viv, _ = _check(2.0, 4.0, 0.05)
    assert viv.stability_parameter == pytest.approx(math.pi**2 * 4.0 * 0.05)


@pytest.mark.parametrize("damping_ratio, expected", [
    (KS_LIMIT / math.pi**2, True),      # K_S = 1.8 exactly: inclusive
    (ABOVE / math.pi**2, False),        # just above the cutoff
    (2.0 / math.pi**2, False),          # K_S = 2: the old band flagged this
])
def test_check_reduced_velocity_ks_cutoff(damping_ratio, expected):
    viv, il = _check(2.0, 1.0, damping_ratio)
    assert (viv.stability_parameter <= KS_LIMIT) is expected
    assert il is expected


@pytest.mark.parametrize("vr, expected", [
    (math.nextafter(1.0, 0.0), False), (1.0, True), (3.5, True), (4.0, True),
    (4.5, True), (math.nextafter(4.5, 5.0), False),
])
def test_check_reduced_velocity_band_edges(vr, expected):
    _, il = _check(vr, 1.0, LOW_KS / math.pi**2)
    assert il is expected


def _rows(vr, ks, in_line=None):
    """One mode, f_n = 1 Hz, D = 1 m and a point current envelope, so V_R = U."""
    settings = {"current_envelope_m_s": {"minimum": vr, "maximum": vr}, "n_modes": 1}
    beam = SimpleNamespace(natural_frequency=lambda mode: 1.0)
    viv = SimpleNamespace(
        outer_diameter=1.0, stability_parameter=ks, reynolds_number=1e5, st=0.2,
    )
    return workflow._mode_rows(settings, beam, viv, in_line)


@pytest.mark.parametrize("ks, expected", [
    (KS_LIMIT, True), (ABOVE, False), (2.0, False),
])
def test_mode_rows_ks_cutoff(ks, expected):
    (row,) = _rows(2.0, ks)
    assert row["il_lock_in"] is expected
    assert row["cf_lock_in"] is False  # V_R = 2 is below the 3 to 16 band


@pytest.mark.parametrize("vr, expected", [
    (math.nextafter(1.0, 0.0), False), (1.0, True), (4.5, True),
    (math.nextafter(4.5, 5.0), False),
])
def test_mode_rows_band_edges(vr, expected):
    (row,) = _rows(vr, LOW_KS)
    assert row["il_lock_in"] is expected


def test_declared_in_line_block_keeps_its_own_band_above_the_cutoff():
    """A declared DNV-RP-F105 in_line block is not gated by the C205 K_S limit."""
    in_line = SimpleNamespace(band=(1.0, 4.5), maximum_amplitude=lambda lo, hi: 0.1)
    (row,) = _rows(2.0, 2.0, in_line)
    assert row["il_lock_in"] is True
