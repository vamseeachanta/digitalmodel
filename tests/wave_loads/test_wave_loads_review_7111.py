"""Code-review fixes in wave_loads found by the module report (#7111).

F1: ``keulegan_carpenter`` returned NaN or infinity for a non-finite input and
read a bool as 0 or 1; KC = u_m T / D needs finite real numbers (the
package's own rule for bools, #6378).
F2: ``dnv_wake_amplification`` and ``dnv_coefficients`` took a negative or NaN
caller ``psi_high_kc`` (DNV-RP-C205 Sec. 6.7.2, KC >= 12) and gave a negative
drag coefficient: psi -2 gave Cd -1.3. ``reference_bases`` already refuses
such a value.
"""

import math

import pytest

from digitalmodel.wave_loads import (
    dnv_cm,
    dnv_coefficients,
    dnv_wake_amplification,
    keulegan_carpenter,
)


def test_keulegan_carpenter_value():
    # KC = u_m T / D = 2.5 x 12 / 1.5 = 20.
    assert keulegan_carpenter(2.5, 12.0, 1.5) == pytest.approx(20.0, rel=1e-15)


@pytest.mark.parametrize(
    "args",
    [(math.nan, 10.0, 1.0), (math.inf, 10.0, 1.0), (1.0, 10.0, math.nan),
     (1.0, math.inf, 1.0), (True, 10.0, 1.0), (1.0, 10.0, True), ("1", 10.0, 1.0)],
)
def test_keulegan_carpenter_refuses_non_finite_bool_and_text(args):
    with pytest.raises(ValueError):
        keulegan_carpenter(*args)


@pytest.mark.parametrize("psi", [-2.0, 0.0, math.nan, math.inf])
def test_wake_amplification_refuses_bad_high_kc_psi(psi):
    with pytest.raises(ValueError, match="psi_high_kc"):
        dnv_wake_amplification(15.0, 0.65, psi)
    with pytest.raises(ValueError, match="psi_high_kc"):
        dnv_coefficients(15.0, 0.0, psi)


def test_wake_amplification_keeps_a_valid_high_kc_psi():
    # Smooth: C_DS 0.65, Cd = C_DS psi = 0.65 x 1.1; Cm = max(2 - 0.044 x 12, 1.6) = 1.6.
    c = dnv_coefficients(15.0, 0.0, 1.1)
    assert c.cd == pytest.approx(0.715, rel=1e-12)
    assert c.cm == pytest.approx(1.6, rel=1e-12)


@pytest.mark.parametrize("kc", [True, False])
def test_kc_bool_refused_by_dnv_rules(kc):
    with pytest.raises(ValueError):
        dnv_cm(kc, 0.65)
    with pytest.raises(ValueError):
        dnv_wake_amplification(kc, 0.65)


def test_reference_sea_state_drives_design_wave():
    from digitalmodel.wave_loads import reference_spread

    rows = reference_spread(hs=15, tp=16)
    row = next(r for r in rows if r.basis.coefficient_rule == "api"
               and r.basis.surface == "rough" and r.basis.kinematics_factor == 1
               and not r.basis.sensitivity)
    wave = row.wave_only
    assert (wave.height, wave.period) == pytest.approx((1.86 * 15, 0.9 * 16))
    assert row.combined.base_shear == pytest.approx(1557237, rel=1e-5)


def test_deep_short_wave_integrates_surface_layer():
    from digitalmodel.wave_loads import AiryWave, morison_member_load

    wave = AiryWave(0.2, 2, 3000, "none")
    load = morison_member_load(wave, 0.3, 0.65, 1.6)
    # Deep-water Airy inertia varies as exp(kz), with centroid at -1/k.
    force = 1025 * 1.6 * math.pi * 0.3**2 / 4 * 0.1 * 9.80665
    assert load.base_shear == pytest.approx(force)
    assert load.overturning_moment == pytest.approx(force * (3000 - 1 / wave.k))


def test_deep_short_wave_resolves_both_current_ramps():
    from digitalmodel.current_loads.profiles import TabulatedProfile
    from digitalmodel.wave_loads import AiryWave, morison_member_load

    wave = AiryWave(0.5, 4, 1000, "none")
    current = TabulatedProfile(
        (0, 390, 420, 450, 1000), (0.1, 0.1, 1.0, 0.1, 0.1), 1000
    )
    load = morison_member_load(wave, 0.3, 0.65, 1.6, current=current)
    # Synthetic case. Each linear ramp averages (0.01 + 0.1 + 1)/3 in U².
    # Integral U² = 10 + 60*(0.37 - 0.01) = 31.6, first moment about the
    # bed = 5000 + 21.6*580 = 17528. At the ramps exp(-k s) < 1e-42.
    # Add the wave terms using integral exp(-n k s) = 1/(n k) with lever
    # 1000 - 1/(n k), n = 1, 2. Maximise each phase curve separately.
    assert load.base_shear == pytest.approx(3444.402478, abs=1e-5)
    assert load.overturning_moment == pytest.approx(2036944.938339, abs=1e-4)
