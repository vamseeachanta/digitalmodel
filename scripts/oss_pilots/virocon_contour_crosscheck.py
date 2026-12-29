# Copyright (c) 2026 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
# ABOUTME: Hydro scout pilot: virocon 2.4.0 environmental contours against
# ABOUTME: hydrodynamics.extreme_value.iform_contour_hs_tp on one Hs-Tp model.
"""virocon environmental contours against the repository IFORM contour.

virocon (MIT, https://github.com/virocon-organization/virocon) fits joint
metocean models and computes IFORM, ISORM, direct-sampling and highest-density
contours. It is already in ``uv.lock`` as a transitive dependency of the
optional ``metocean`` extra (metocean-stats). It is optional here and never a
required dependency.

Three checks, all on the synthetic Hs-Tp model of
``tests/unit/hydrodynamics/test_extreme_value.py`` (3-parameter Weibull Hs,
shape 1.4, scale 2.0 m, location 0.5 m; conditional lognormal Tp with
mu(h) = 0.5 + 1.2 h**0.25 and sigma(h) = 0.06 + 0.25 exp(-0.3 h)). The
coefficients are illustrative, not fitted to any site.

1. Implementation: virocon ``IFORMContour`` against ``iform_contour_hs_tp``
   at the same 100-year, 3-hour exceedance probability.
2. Method spread: IFORM, ISORM and highest-density contours of the same model.
   IFORM's alpha is a marginal exceedance probability per sea state; ISORM and
   the highest-density contour use the total probability outside the contour,
   so their contours are larger by construction (Mackay and Haselsteiner 2021).
3. Fit recovery: virocon fits the model to a seeded 20-year sample of 3-hour
   sea states drawn from the known model; the fitted coefficients go into the
   repository IFORM function and the contour extremes are compared with the
   known-model contour.

Run in an isolated environment::

    uv run --no-project --python 3.12 --no-sources \
        --with 'assetutilities @ git+https://github.com/vamseeachanta/assetutilities.git@v0.2.1' \
        --with 'wkhtmltopdf==0.2' --with-editable '.[test]' --with virocon==2.4.0 \
        python scripts/oss_pilots/virocon_contour_crosscheck.py
"""

from __future__ import annotations

import time
import warnings

import numpy as np
from scipy import stats

from digitalmodel.hydrodynamics.extreme_value import iform_beta, iform_contour_hs_tp

HS_WEIBULL = (1.4, 2.0, 0.5)  # shape, scale (m), location (m)
TP_LOGNORMAL = ((0.5, 1.2, 0.25), (0.06, 0.25, -0.3))
RETURN_PERIOD_YEARS = 100.0
SEA_STATE_HOURS = 3.0
N_POINTS = 72
SAMPLE_YEARS = 20
SEED = 20261229


def _virocon():
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", SyntaxWarning)
        import virocon
    return virocon


def alpha() -> float:
    """Per-sea-state exceedance probability, same convention as ``iform_beta``."""
    return SEA_STATE_HOURS / (RETURN_PERIOD_YEARS * 365.25 * 24)


def known_model(hs_weibull=HS_WEIBULL, tp_lognormal=TP_LOGNORMAL):
    """virocon GlobalHierarchicalModel with fixed (unfitted) coefficients."""
    v = _virocon()
    shape, scale, loc = hs_weibull
    (a0, a1, a2), (b0, b1, b2) = tp_lognormal

    def power3(x, a=a0, b=a1, c=a2):
        return a + b * x**c

    def exp3(x, a=b0, b=b1, c=b2):
        return a + b * np.exp(c * x)

    descriptions = [
        {"distribution": v.WeibullDistribution(alpha=scale, beta=shape, gamma=loc)},
        {
            "distribution": v.LogNormalDistribution(),
            "conditional_on": 0,
            "parameters": {
                "mu": v.DependenceFunction(power3),
                "sigma": v.DependenceFunction(exp3),
            },
        },
    ]
    return v.GlobalHierarchicalModel(descriptions)


def ours(hs_weibull=HS_WEIBULL, tp_lognormal=TP_LOGNORMAL):
    beta = iform_beta(RETURN_PERIOD_YEARS, SEA_STATE_HOURS)
    hs, tp = iform_contour_hs_tp(beta, hs_weibull, tp_lognormal, N_POINTS)
    return hs[:-1], tp[:-1]  # drop the closing point; virocon does not repeat it


def implementation_check() -> dict:
    v = _virocon()
    hs, tp = ours()
    t0 = time.perf_counter()
    contour = v.IFORMContour(known_model(), alpha(), n_points=N_POINTS)
    elapsed = time.perf_counter() - t0
    xy = contour.coordinates
    return {
        "beta_ours": iform_beta(RETURN_PERIOD_YEARS, SEA_STATE_HOURS),
        "beta_virocon": float(contour.beta),
        "max_rel_hs": float(np.max(np.abs(xy[:, 0] - hs) / hs)),
        "max_rel_tp": float(np.max(np.abs(xy[:, 1] - tp) / tp)),
        "hs_max": float(hs.max()),
        "tp_max": float(tp.max()),
        "seconds": elapsed,
    }


def method_spread(include_hdc: bool = True) -> list[dict]:
    v = _virocon()
    model = known_model()
    methods = [("IFORM", v.IFORMContour), ("ISORM", v.ISORMContour)]
    if include_hdc:
        methods.append(("highest density", v.HighestDensityContour))
    rows = []
    for name, cls in methods:
        t0 = time.perf_counter()
        contour = (
            cls(model, alpha())
            if cls is v.HighestDensityContour
            else cls(model, alpha(), n_points=180)
        )
        xy = contour.coordinates
        rows.append(
            {
                "method": name,
                "hs_max": float(xy[:, 0].max()),
                "tp_at_hs_max": float(xy[np.argmax(xy[:, 0]), 1]),
                "tp_max": float(xy[:, 1].max()),
                "seconds": time.perf_counter() - t0,
            }
        )
    return rows


def synthetic_sample(years: int = SAMPLE_YEARS, seed: int = SEED) -> np.ndarray:
    rng = np.random.default_rng(seed)
    n = int(round(years * 365.25 * 24 / SEA_STATE_HOURS))
    shape, scale, loc = HS_WEIBULL
    hs = stats.weibull_min.rvs(shape, loc=loc, scale=scale, size=n, random_state=rng)
    (a0, a1, a2), (b0, b1, b2) = TP_LOGNORMAL
    mu = a0 + a1 * hs**a2
    sigma = b0 + b1 * np.exp(b2 * hs)
    tp = np.exp(mu + sigma * rng.standard_normal(n))
    return np.column_stack([hs, tp])


def fit_recovery(weibull_method: str = "MoM") -> dict:
    """Fit with virocon's DNV-form model and feed the coefficients to our IFORM."""
    v = _virocon()
    from virocon.predefined import get_DNVGL_Hs_Tz

    data = synthetic_sample()
    descriptions, fits, _ = get_DNVGL_Hs_Tz()
    fits = [{"method": weibull_method}, None]
    model = v.GlobalHierarchicalModel(descriptions)
    t0 = time.perf_counter()
    model.fit(data, fits)
    elapsed = time.perf_counter() - t0
    w, ln = model.distributions
    hs_w = (w.beta, w.alpha, w.gamma)
    mu_p = tuple(ln.conditional_parameters["mu"].parameters.values())
    sg_p = tuple(ln.conditional_parameters["sigma"].parameters.values())
    hs_f, tp_f = ours(hs_w, (mu_p, sg_p))
    hs_t, tp_t = ours()
    return {
        "method": weibull_method,
        "n_sea_states": len(data),
        "hs_weibull": hs_w,
        "mu": mu_p,
        "sigma": sg_p,
        "hs_max_fit": float(hs_f.max()),
        "hs_max_true": float(hs_t.max()),
        "tp_max_fit": float(tp_f.max()),
        "tp_max_true": float(tp_t.max()),
        "seconds": elapsed,
    }


def main() -> None:
    imp = implementation_check()
    print(f"beta ours {imp['beta_ours']:.6f}  virocon {imp['beta_virocon']:.6f}")
    print(
        f"IFORM {N_POINTS} points: max relative difference Hs {imp['max_rel_hs']:.2e}, "
        f"Tp {imp['max_rel_tp']:.2e}; Hs max {imp['hs_max']:.3f} m, Tp max {imp['tp_max']:.3f} s; "
        f"virocon {imp['seconds'] * 1e3:.1f} ms"
    )
    print("\nmethod           Hs max (m)  Tp at Hs max (s)  Tp max (s)  time (s)")
    for r in method_spread():
        print(
            f"{r['method']:<16} {r['hs_max']:10.3f}  {r['tp_at_hs_max']:16.3f}  {r['tp_max']:10.3f}  {r['seconds']:8.3f}"
        )
    print()
    for m in ("MoM", "mle"):
        f = fit_recovery(m)
        print(
            f"fit ({f['method']}, {f['n_sea_states']} sea states, {f['seconds']:.2f} s): "
            f"Weibull shape/scale/loc {', '.join(f'{x:.4f}' for x in f['hs_weibull'])}; "
            f"mu {', '.join(f'{x:.4f}' for x in f['mu'])}; sigma {', '.join(f'{x:.4f}' for x in f['sigma'])}"
        )
        print(
            f"   Hs max {f['hs_max_fit']:.3f} m vs {f['hs_max_true']:.3f} m "
            f"({100 * (f['hs_max_fit'] / f['hs_max_true'] - 1):+.2f} %); "
            f"Tp max {f['tp_max_fit']:.3f} s vs {f['tp_max_true']:.3f} s "
            f"({100 * (f['tp_max_fit'] / f['tp_max_true'] - 1):+.2f} %)"
        )


if __name__ == "__main__":
    main()
