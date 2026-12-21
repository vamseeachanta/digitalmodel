"""Independent arithmetic for the synthetic unit comparison, SI units.

Morison basis: wave register api2a.current.combination, 21st ed.,
2.3.1b(6)-(7), to verify. Wind basis: DNV 2010 5.2.1 / 5.3.1.
"""
import csv
import math
from pathlib import Path

import numpy as np
import pytest
from scipy.optimize import brentq

from digitalmodel.wave_loads.combined import comparison, profile_rows, profiles
from digitalmodel.wave_loads.loads import morison_member_load
from digitalmodel.wave_loads.theory import AiryWave
from digitalmodel.current_loads.profiles import slab_profile


def test_slab_and_power_hand():
    rows = {r['profile']: r for r in profile_rows()}
    for name, alpha in [('slab', 0), ('river', 1/6), ('tidal', 1/7)]:
        assert rows[name]['force_N'] == pytest.approx(512.5*100/(2*alpha+1), rel=1e-11)
        assert rows[name]['moment_Nm'] == pytest.approx(512.5*100**2/(2*alpha+2), rel=1e-11)
    # Independent linear shear integral over the top 50 m.
    assert rows['wind-generated']['force_N'] == pytest.approx(512.5*50/3)
    assert rows['wind-generated']['moment_Nm'] == pytest.approx(512.5*(100*50/3-50**2/12))
    for profile, _ in profiles().values():
        assert profile.speed(0) == 1


def hand_series(current=1., wind=0.):
    """Closed-form depth integrals; no production wave, load or peak calls."""
    d, a, omega, rho = 100., 1., 2*math.pi/16, 1025.
    k = brentq(lambda k: (omega-k*current)**2-9.80665*k*math.tanh(k*d), .0001, .05, xtol=1e-15)
    sigma = omega-k*current
    b = sigma*a/math.sinh(k*d)
    j1 = math.sinh(k*d)/k
    j2 = d/2+math.sinh(2*k*d)/(4*k)
    m1 = d*math.sinh(k*d)/k-(math.cosh(k*d)-1)/k**2
    m2 = d*d/4+d*math.sinh(2*k*d)/(4*k)-(math.cosh(2*k*d)-1)/(8*k*k)
    theta = np.linspace(0, 2*math.pi, 200001)
    c, s = np.cos(theta), np.sin(theta)
    # For U=1 this case never reverses, so |U+u|(U+u)=(U+u)^2.
    assert current > b*math.cosh(k*d)
    force = rho/2*(current**2*d+2*current*b*c*j1+b*b*c*c*j2)
    force += rho*math.pi/4*omega*b*s*j1+wind
    moment = rho/2*(current**2*d*d/2+2*current*b*c*m1+b*b*c*c*m2)
    moment += rho*math.pi/4*omega*b*s*m1+wind*110
    return 2*math.pi/sigma, float(np.abs(force).max()), float(np.abs(moment).max())


def test_airy_uniform_current_and_total_hand():
    period, force, moment = hand_series()
    result = morison_member_load(AiryWave(2, period, 100, stretching='none'),
                                1, 1, 1, current=slab_profile(1, 100), accel_scale=period/16)
    assert result.base_shear == pytest.approx(force, rel=1e-8)
    assert result.overturning_moment == pytest.approx(moment, rel=1e-8)
    _, total, total_moment = hand_series(wind=.5*1.225*30**2)
    rows = comparison()
    assert rows[-1]['peak_force_N'] == pytest.approx(total, rel=1e-8)
    assert rows[-1]['peak_moment_Nm'] == pytest.approx(total_moment, rel=1e-8)
    assert rows[0]['peak_force_N'] == pytest.approx(551.25)
    assert rows[-1]['force_bias_percent'] < 0


def test_refinement_and_steady_pairs():
    normal, refined = comparison(), comparison(n_z=128, n_phase=1440)
    for a, b in zip(normal, refined):
        for key in ('peak_force_N', 'peak_moment_Nm'):
            assert a[key] == pytest.approx(b[key], rel=1e-8)
    for row in (normal[3], normal[4]):
        assert row['force_bias_percent'] == pytest.approx(0, abs=1e-8)
    # No-current wave remains symmetric; adding signed external force before
    # absolute peak extraction must find the opposite phase for opposing wind.
    wave = AiryWave(2, 16, 100, stretching='none')
    plus = morison_member_load(wave, 1, 1, 1, steady_force=500)
    minus = morison_member_load(wave, 1, 1, 1, steady_force=-500)
    assert plus.base_shear == pytest.approx(minus.base_shear, rel=1e-9)


@pytest.mark.parametrize('inputs', [{'height': 20}, {'wind_speed': float('nan')},
                                   {'current_speed': -1}, {'depth': 0},
                                   {'wind_height': .5}, {'n_phase': 2}])
def test_invalid_inputs(inputs):
    with pytest.raises(ValueError):
        comparison(**inputs)


def test_published_tables_match():
    root = Path(__file__).resolve().parents[2]/'docs/domains/environmental-loads'
    expected = [r for d in (50., 100., 200.) for s in (.5, 1., 2.) for r in profile_rows(d, s)]
    for filename, rows in [('flow-unit-lookup.csv', expected), ('combined-unit-lookup.csv', comparison())]:
        with (root/filename).open(encoding='utf-8') as stream:
            saved = list(csv.DictReader(stream))
        assert len(saved) == len(rows)
        for got, want in zip(saved, rows):
            for key, value in want.items():
                if key.endswith('_phase_rad'):
                    # The load is flat at its peak, so the peak's phase is only located to
                    # about sqrt(machine epsilon), 1e-8 rad, and differs between platforms.
                    assert float(got[key]) == pytest.approx(value, abs=1e-6)
                elif isinstance(value, (float, int)):
                    assert float(got[key]) == pytest.approx(value, rel=1e-12, abs=1e-10)
                else:
                    assert got[key] == value
