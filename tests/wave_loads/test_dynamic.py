"""Independent equilibrium, transfer-function and transient arithmetic."""
import csv
import numpy as np
import pytest
from digitalmodel.wave_loads.dynamic import response, water_force, DEFAULT, validate


def test_constant_equilibrium_and_undamped_step():
    mass, period, force = 1000., 10., 200.
    k = mass*(2*np.pi/period)**2
    t = np.arange(0, 30, .01)
    equilibrium = response(np.full(t.size, force), .01, period, .05, mass, force/k)
    assert equilibrium == pytest.approx(np.full(t.size, force/k), abs=1e-12)
    step = response(np.full(t.size, force), .01, period, 0, mass)
    exact = force/k*(1-np.cos(2*np.pi*t/period))
    assert np.max(abs(step-exact)) < 4e-5
    assert step.max()/(force/k) == pytest.approx(2, abs=1e-7)


@pytest.mark.parametrize('ratio', [.5, 1., 2.])
def test_harmonic_amplification(ratio):
    dt, period, damping = .02, 10., .05
    t = np.arange(0, 600, dt)
    omega = 2*np.pi/period
    y = response(np.cos(ratio*omega*t), dt, period, damping, mass=1)
    amplitude = 1/omega**2/np.sqrt((1-ratio**2)**2+(2*damping*ratio)**2)
    assert np.max(abs(y[t > 400])) == pytest.approx(amplitude, rel=.001)


def test_narrow_band_variance():
    # Orthogonal lines over a 1000 s observation; exact Parseval variance.
    dt, period, damping = .05, 50., .02
    t = np.arange(-5000, 1000, dt)
    frequencies = np.array([.018, .019, .020, .021, .022])
    amplitudes = np.array([1., 2., 3., 2., 1.])
    force = sum(a*np.cos(2*np.pi*f*t+.7*i) for i, (f,a) in enumerate(zip(frequencies, amplitudes)))
    y = response(force, dt, period, damping, mass=1)[-20000:]
    wn = 2*np.pi/period
    w = 2*np.pi*frequencies
    expected = np.sum(amplitudes**2/2/((wn**2-w**2)**2+(2*damping*wn*w)**2))
    assert np.var(y) == pytest.approx(expected, rel=.001)


def test_water_against_independent_depth_integrals():
    from scipy.optimize import brentq
    g, depth, speed, omega = 9.80665, 100., 1., 2*np.pi/16
    q = brentq(lambda q: (omega-q*speed)**2-g*q*np.tanh(q*depth), .001, .1)
    intrinsic = omega-q*speed
    # At phase zero acceleration is zero and all velocities positive.
    a = intrinsic/np.sinh(q*depth)
    integral_u = a*np.sinh(q*depth)/q
    integral_u2 = a*a*(depth/2+np.sinh(2*q*depth)/(4*q))
    expected = .5*1025*(depth+2*integral_u+integral_u2)
    assert water_force(np.array([0.]))[0] == pytest.approx(expected, rel=1e-7)


def test_resonant_water_time_step():
    peaks = []
    for dt in (.25, .125):
        t = np.arange(-2048., 3600., dt)
        force = water_force(t)
        k = 1000*(2*np.pi/16)**2
        x = response(force, dt, 16, .01, initial=force.mean()/k)
        peaks.append(np.max(abs(x[t >= 0])))
    assert peaks[0]/peaks[1] == pytest.approx(1, rel=.015)


def test_settling_input_guard():
    validate(DEFAULT)
    with pytest.raises(ValueError):
        validate(dict(DEFAULT, settling_efolds=2))
    with pytest.raises(ValueError):
        validate(dict(DEFAULT, seeds=[0]*10))


def test_extended_spectrum_parseval():
    from digitalmodel.wind.mooring import spectrum_series, npd_spectrum
    for duration in (3600, 7200, 14400):
        wind = spectrum_series(25., 0, duration=duration)
        frequency = np.fft.rfftfreq(len(wind), .5)[1:-1]
        assert wind.mean() == pytest.approx(25.)
        assert wind.var() == pytest.approx(sum(npd_spectrum(frequency,25.))/duration)


def test_saved_lookup_arithmetic():
    import csv
    from pathlib import Path
    folder = Path(__file__).resolve().parents[2]/'docs/domains/environmental-loads'
    rows = list(csv.DictReader((folder/'dynamic-seeds.csv').open()))
    assert len(rows) == 1500
    steady = .5*1.225*(60*.514444)**2
    for row in rows:
        k = float(row['mass_kg'])*(2*np.pi/float(row['period_s']))**2
        peak = float(row['peak_response_m'])
        assert float(row['amplification_peak']) == pytest.approx(peak*k/float(row['peak_load_N']))
        assert float(row['amplification_30s']) == pytest.approx(peak*k/steady)


def test_saved_slice_reproduces():
    import csv
    from pathlib import Path
    from digitalmodel.wave_loads.dynamic import study
    path = Path(__file__).resolve().parents[2]/'docs/domains/environmental-loads/dynamic-seeds.csv'
    with path.open() as stream:
        saved = [r for r in csv.DictReader(stream) if float(r['period_s']) == 200 and float(r['damping_ratio']) == .01]
    actual = study(dict(DEFAULT, periods_s=[200], damping_ratios=[.01]))
    for a, b in zip(actual, saved):
        assert a['case'] == b['case']
        for key in ('mean_response_m', 'peak_response_m', 'amplification_peak'):
            assert a[key] == pytest.approx(float(b[key]), rel=1e-7)


@pytest.mark.parametrize('period', [1., 16., 200.])
def test_time_step_startup_and_periodic_duration(period):
    from digitalmodel.wind.mooring import spectrum_series
    source = .5*1.225*spectrum_series(24.822786, 0)**2
    k = 1000*(2*np.pi/period)**2
    def run(dt, efolds, hours=1):
        burn = int(np.ceil(efolds*period/(2*np.pi*.01)/dt))
        t = (np.arange(burn+int(hours*3600/dt))-burn)*dt
        f = np.interp(t % 3600, np.arange(7201)*.5, np.r_[source,source[0]])
        return response(f, dt, period, .01, initial=f.mean()/k)[burn:]
    dt = .5/np.ceil(.5/min(.25,period/40))
    base = run(dt, 8, 2)
    half = run(dt/2, 8)
    settled = run(dt, 12)
    first = base[:len(settled)]
    assert np.max(abs(first))/np.max(abs(half)) == pytest.approx(1, rel=.015)
    assert np.max(abs(first))/np.max(abs(settled)) == pytest.approx(1, rel=.001)
    assert np.max(abs(first))/np.max(abs(base[len(settled):])) == pytest.approx(1, rel=.001)


@pytest.mark.parametrize("period,damping", [(16, .01), (50, .05), (200, .2)])
def test_saved_wind_ratios_match_the_frequency_domain_solution(period, damping):
    """Exact periodic steady state; shares the wind record but not the integrator."""
    from digitalmodel.wind.mooring import comparison, spectrum_series

    rows = comparison()
    steady = next(r["F_N"] for r in rows if r["code"] == "OCIMF MEG4 (2018)")
    ratios = []
    for seed in range(10):
        force = .5*1.225*spectrum_series(rows[0]["U_m_s"], seed)**2
        r = np.fft.rfftfreq(len(force), .5)*period
        transfer = 1/(1-r**2+2j*damping*r)
        spring_force = np.fft.irfft(np.fft.rfft(force)*transfer, n=len(force))
        ratios.append(np.abs(spring_force).max()/steady)
    with open("docs/domains/environmental-loads/dynamic-lookup.csv", encoding="utf-8") as stream:
        saved = next(r for r in csv.DictReader(stream) if r["case"] == "wind"
                     and float(r["period_s"]) == period and float(r["damping_ratio"]) == damping)
    assert float(saved["amplification_30s_mean"]) == pytest.approx(np.mean(ratios), rel=.01)


def test_response_unsigned_and_int32_force_keep_sign():
    """Unsigned samples are not negated in place; uint8 0, 1 equals float 0, 1."""
    expected = response(np.array([0., 1.]), .1, 10, 0)
    for dtype in (np.uint8, np.uint64, np.int32):
        got = response(np.array([0, 1], dtype=dtype), .1, 10, 0)
        assert got == pytest.approx(expected, abs=1e-15)
    assert expected[1] > 0


@pytest.mark.parametrize('force', [
    np.array(['2026-01-01', '2026-01-02'], dtype='datetime64[D]'),
    np.array(['2026-01-01', 'NaT'], dtype='datetime64[D]'),
    np.array([1, 2], dtype='timedelta64[s]'),
    np.array([np.datetime64('2026-01-01'), np.datetime64('2026-01-02')], dtype=object),
    np.array([np.timedelta64(1, 's'), np.timedelta64(2, 's')], dtype=object),
    [1., np.nan], [1., None], [1., True], np.array([True, False]),
    np.array([1+0j, 2+0j]), ['1', '2'], np.array([1., np.inf]),
    np.ma.array([1., 2.], mask=[False, True]),
])
def test_response_refuses_non_force_samples(force):
    with pytest.raises((TypeError, ValueError)):
        response(force, .1, 10, 0)


@pytest.mark.parametrize('kwargs', [
    dict(dt=0), dict(dt=np.nan), dict(dt=True), dict(dt=np.timedelta64(1, 's')),
    dict(period=-1), dict(period=None), dict(damping=-.1), dict(damping=np.bool_(False)),
    dict(mass=0), dict(mass='1000'), dict(initial=np.nan), dict(initial=1j),
])
def test_response_refuses_bad_scalars(kwargs):
    args = dict(dt=.1, period=10, damping=0, mass=1000., initial=0.)
    args.update(kwargs)
    with pytest.raises((TypeError, ValueError)):
        response(np.array([0., 1.]), **args)
