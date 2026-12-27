"""Synthetic force-driven unit oscillator study, using the shared Newmark solver."""
from __future__ import annotations

import numpy as np
from functools import lru_cache
from digitalmodel.common import validate as common_validate
from digitalmodel.seismic.sdof import integrate_sdof
from digitalmodel.wind.mooring import comparison, spectrum_series
from digitalmodel.wave_loads.loads import line_load
from digitalmodel.wave_loads.theory import AiryWave, apparent_period

DEFAULT = dict(periods_s=[1, 2, 5, 10, 16, 20, 50, 100, 150, 200],
               damping_ratios=[.01, .02, .05, .1, .2], seeds=list(range(10)),
               mass_kg=1000., max_dt_s=.25, settling_efolds=8., duration_s=3600.)


def response(force, dt, period, damping, mass=1000., initial=0.):
    """Return displacement; -F/m maps applied force to the shared solver RHS.

    The solver's absolute acceleration is not a physical output of this mapping.

    Accepted domain: ``force`` is a one-dimensional sequence of at least two
    finite real samples in N (signed, unsigned or float integers included);
    ``dt``, ``period`` and ``mass`` are finite positive real scalars (s, s,
    kg); ``damping`` is a finite nonnegative real scalar (the solver also
    bounds it); ``initial`` is a finite real scalar in m. Booleans, NaN,
    None, complex, masked, date and time values, and text are refused by the
    shared checks before any negation or division.
    """
    samples = common_validate.finite_values('force', force)
    dt = common_validate.positive('dt', dt)
    period = common_validate.positive('period', period)
    damping = common_validate.non_negative('damping', damping)
    mass = common_validate.positive('mass', mass)
    initial = common_validate.finite('initial', initial)
    return integrate_sdof(np.arange(len(samples))*dt, -samples/mass,
                          natural_period_s=period, damping_ratio=damping,
                          mass_kg=mass, initial_displacement_m=initial).relative_displacement_m


@lru_cache(maxsize=1)
def _water_table():
    """Reference H=2 m, T=16 s, depth=100 m, uniform current=1 m/s, D=1 m.

    Existing Morison engine, 64 depth points; fixed-frame phase decreases in time.
    Interpolate a 4096-point periodic force table to bound memory use.
    """
    tap, _, _ = apparent_period(16, 100, 1)
    wave = AiryWave(2, tap, 100, stretching="none")
    z, weights = np.polynomial.legendre.leggauss(64)
    z = 50*z-50
    phases = np.linspace(0, 2*np.pi, 4097)
    forces = [50*np.dot(weights, line_load(wave, p, z, 1, 1, 1,
              current=lambda s: np.ones_like(s), accel_scale=tap/16)) for p in phases]
    return phases, forces


def water_force(time):
    """Periodic reference Morison force, with fixed-frame period 16 s."""
    phases, forces = _water_table()
    return np.interp((-2*np.pi*np.asarray(time)/16) % (2*np.pi), phases, forces)


def validate(config):
    """Refuse a configuration outside the study's domain.

    Accepted domain: exactly the keys of ``DEFAULT``. ``periods_s`` and
    ``damping_ratios`` are nonempty one-dimensional sequences of finite
    positive reals (at most five damping ratios, each below 1). ``seeds`` holds
    at least ten distinct nonnegative Python or NumPy integers. ``mass_kg``,
    ``max_dt_s``, ``settling_efolds`` (at least 8) and ``duration_s`` (a whole
    number of hours) are finite positive real scalars. Booleans, NaN, None,
    complex, masked, time and text values are refused by the shared checks.
    """
    if set(config) != set(DEFAULT):
        raise ValueError('input keys must match the synthetic example')
    for name in ('periods_s', 'damping_ratios'):
        v = common_validate.finite_values(name, config[name])
        if v.ndim != 1 or not len(v) or np.any(v <= 0):
            raise ValueError(name + ' must contain positive finite values')
    if np.any(np.asarray(config['damping_ratios'], dtype=float) >= 1):
        raise ValueError('this settling study requires undercritical damping')
    if len(config['damping_ratios']) > 5:
        raise ValueError('at most five damping curves are supported')
    seeds = config['seeds']
    try:
        values = common_validate.non_negative_values('seeds', seeds)
    except (TypeError, ValueError) as exc:
        raise ValueError('at least ten distinct nonnegative integer seeds required') from exc
    integral = all(isinstance(s, (int, np.integer)) for s in seeds)
    if values.ndim != 1 or len(values) < 10 or not integral or len(set(int(s) for s in seeds)) != len(values):
        raise ValueError('at least ten distinct nonnegative integer seeds required')
    for name in ('mass_kg', 'max_dt_s', 'settling_efolds', 'duration_s'):
        try:
            common_validate.positive(name, config[name])
        except (TypeError, ValueError) as exc:
            raise ValueError(name + ' must be positive and finite') from exc
    if config['settling_efolds'] < 8:
        raise ValueError('at least eight settling e-folds required')
    if config['duration_s'] < 3600 or config['duration_s'] % 3600:
        raise ValueError('duration must be a positive whole number of hours')


# Successive step halvings must agree within this fraction for every peak.
PEAK_TOLERANCE = .005
MAX_HALVINGS = 7


def _solve(cfg, period, damping, dt, winds):
    """Water and per-seed wind responses on one grid, burn-in removed."""
    k = cfg['mass_kg']*(2*np.pi/period)**2
    duration = cfg['duration_s']
    burn = int(np.ceil(cfg['settling_efolds']*period/(2*np.pi*damping)/dt))
    n = int(round(duration/dt))
    time = (np.arange(burn+n)-burn)*dt
    water = water_force(time)
    yw = response(water, dt, period, damping, cfg['mass_kg'], water.mean()/k)[burn:]
    wind = {}
    for seed, source in winds.items():
        force = np.interp(time % duration, np.arange(len(source)+1)*.5, np.r_[source, source[0]])
        y = response(force, dt, period, damping, cfg['mass_kg'], force.mean()/k)[burn:]
        wind[seed] = (force[burn:], y)
    return water[burn:], yw, wind


def _peaks(solution):
    """Peak of every reported response: water, then wind and combined per seed."""
    water, yw, wind = solution
    out = [np.max(np.abs(yw))]
    for _, y in wind.values():
        out += [np.max(np.abs(y)), np.max(np.abs(y+yw))]
    return np.array(out)


def converged_solution(cfg, period, damping, winds, base_dt):
    """Halve the step until the water, every wind and every combined peak agree.

    Successive peaks must differ by at most PEAK_TOLERANCE of the finer peak;
    the finer solution is returned with its step. Raise if MAX_HALVINGS do not
    suffice.
    """
    dt = base_dt
    previous = _peaks(current := _solve(cfg, period, damping, dt, winds))
    for _ in range(MAX_HALVINGS):
        dt /= 2
        current = _solve(cfg, period, damping, dt, winds)
        peaks = _peaks(current)
        if np.all(np.abs(peaks-previous) <= PEAK_TOLERANCE*peaks):
            return dt, current
        previous = peaks
    raise ValueError("response peaks did not converge under step refinement")


def study(config=None):
    """Per-seed means, absolute peaks and ratios over the retained duration.

    Source wind dt=.5 s, linearly interpolated periodically, fixed for convergence.
    Water and wind act at one generalized coordinate; no modal projection assumed.
    The step starts at min(max_dt_s, period/40), an exact divisor of 0.5 s, and
    halves until the water, wind and combined peaks of every seed converge.
    """
    cfg = DEFAULT.copy() if config is None else config
    validate(cfg)
    basis = comparison()
    steady = next(r['F_N'] for r in basis if r['code'] == 'OCIMF MEG4 (2018)')
    duration = cfg['duration_s']
    winds = {int(s): .5*1.225*spectrum_series(basis[0]['U_m_s'], int(s), duration=duration)**2
             for s in cfg['seeds']}
    rows = []
    for period in cfg['periods_s']:
        # Divide source interval exactly, retaining a common time grid.
        base_dt = .5/np.ceil(.5/min(cfg['max_dt_s'], period/40))
        k = cfg['mass_kg']*(2*np.pi/period)**2
        for damping in cfg['damping_ratios']:
            dt, (water, yw, wind) = converged_solution(cfg, period, damping, winds, base_dt)
            for seed, (force, y) in wind.items():
                for case, load, disp in [('wind', force, y),
                        ('wave_current', water, yw),
                        ('combined', force+water, y+yw)]:
                    peak = float(np.max(np.abs(disp)))
                    load_peak = float(np.max(np.abs(load)))
                    rows.append(dict(case=case, period_s=period, damping_ratio=damping,
                        seed=seed, mass_kg=cfg['mass_kg'], stiffness_N_m=k, dt_s=dt,
                        mean_load_N=float(load.mean()), peak_load_N=load_peak,
                        mean_response_m=float(disp.mean()), peak_response_m=peak,
                        amplification_peak=peak*k/load_peak,
                        amplification_30s=peak*k/steady, load_over_30s=load_peak/steady))
    return rows


def summarize(rows):
    """Sample SD (ddof=1), min and max across independent phase seeds."""
    result = []
    keys = list(dict.fromkeys((r['case'], r['period_s'], r['damping_ratio']) for r in rows))
    metrics = ['mean_load_N', 'peak_load_N', 'mean_response_m', 'peak_response_m',
               'amplification_peak', 'amplification_30s', 'load_over_30s']
    for case, period, damping in keys:
        group = [r for r in rows if (r['case'], r['period_s'], r['damping_ratio']) == (case, period, damping)]
        out = dict(case=case, period_s=period, damping_ratio=damping, seeds=len(group))
        for metric in metrics:
            values = np.array([r[metric] for r in group])
            for suffix, value in [('mean', values.mean()), ('sd', values.std(ddof=1)),
                                  ('min', values.min()), ('max', values.max())]:
                out[metric+'_'+suffix] = float(value)
        result.append(out)
    return result
