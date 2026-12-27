"""Synthetic force-driven unit oscillator study, using the shared Newmark solver."""
from __future__ import annotations

import numpy as np
from functools import lru_cache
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
    """
    return integrate_sdof(np.arange(len(force))*dt, -np.asarray(force, dtype=float)/mass,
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
    if set(config) != set(DEFAULT):
        raise ValueError('input keys must match the synthetic example')
    for name in ('periods_s', 'damping_ratios'):
        v = np.asarray(config[name], dtype=float)
        if v.ndim != 1 or not len(v) or np.any(~np.isfinite(v)) or np.any(v <= 0):
            raise ValueError(name + ' must contain positive finite values')
    if np.any(np.asarray(config['damping_ratios']) >= 1):
        raise ValueError('this settling study requires undercritical damping')
    if len(config['damping_ratios']) > 5:
        raise ValueError('at most five damping curves are supported')
    seeds = config['seeds']
    if len(seeds) < 10 or len(set(seeds)) != len(seeds) or any(type(s) is not int or s < 0 for s in seeds):
        raise ValueError('at least ten distinct nonnegative integer seeds required')
    for name in ('mass_kg', 'max_dt_s', 'settling_efolds', 'duration_s'):
        if not np.isfinite(config[name]) or config[name] <= 0:
            raise ValueError(name + ' must be positive and finite')
    if config['settling_efolds'] < 8:
        raise ValueError('at least eight settling e-folds required')
    if config['duration_s'] < 3600 or config['duration_s'] % 3600:
        raise ValueError('duration must be a positive whole number of hours')


def study(config=None):
    """Per-seed means, absolute peaks and ratios over the retained duration.

    Source wind dt=.5 s, linearly interpolated periodically, fixed for convergence.
    Water and wind act at one generalized coordinate; no modal projection assumed.
    """
    cfg = DEFAULT.copy() if config is None else config
    validate(cfg)
    basis = comparison()
    steady = next(r['F_N'] for r in basis if r['code'] == 'OCIMF MEG4 (2018)')
    duration = cfg['duration_s']
    winds = {s: .5*1.225*spectrum_series(basis[0]['U_m_s'], s, duration=duration)**2 for s in cfg['seeds']}
    rows = []
    for period in cfg['periods_s']:
        # Divide source interval exactly, retaining a common time grid.
        base_dt = .5/np.ceil(.5/min(cfg['max_dt_s'], period/40))
        k = cfg['mass_kg']*(2*np.pi/period)**2
        for damping in cfg['damping_ratios']:
            dt = base_dt
            # Check the water peak near either harmonic of the 16 s forcing.
            near_resonance = any(abs(period / t - 1) <= .1 for t in (8, 16))
            previous = None
            for _ in range(7):
                burn = int(np.ceil(cfg['settling_efolds']*period/(2*np.pi*damping)/dt))
                n = int(round(duration/dt))
                time = (np.arange(burn+n)-burn)*dt
                water = water_force(time)
                yw = response(water, dt, period, damping, cfg['mass_kg'], water.mean()/k)[burn:]
                peak = np.max(np.abs(yw))
                if not near_resonance or (previous is not None and abs(peak-previous) <= .005*peak):
                    break
                previous = peak
                dt /= 2
            else:
                raise ValueError("wave-current peak did not converge under step refinement")
            for seed, source in winds.items():
                force = np.interp(time % duration, np.arange(len(source)+1)*.5, np.r_[source, source[0]])
                y = response(force, dt, period, damping, cfg['mass_kg'], force.mean()/k)[burn:]
                for case, load, disp in [('wind', force[burn:], y),
                        ('wave_current', water[burn:], yw),
                        ('combined', force[burn:]+water[burn:], y+yw)]:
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
