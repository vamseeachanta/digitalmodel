#!/usr/bin/env python3
# ABOUTME: Crack growth scatter study for one offshore girth weld: Monte Carlo over
# ABOUTME: initial flaw depth, Paris C and stress range; life fits; inspection interval.
"""Fatigue crack growth scatter to inspection interval, one riser girth weld.

Run (versions pinned; these are the versions of the published run):

    uv run --with numpy==2.2.6 --with scipy==1.15.3 --with pandas==2.2.3 \
        --with matplotlib==3.10.3 python crack_growth_scatter.py

Inside a digitalmodel checkout the three functions come from
``digitalmodel.fatigue.crack_growth``. To run against a copy of that module
outside an installed package, set ``FCG_MODULE_PATH`` to the folders that hold
``crack_growth.py`` and the ``digitalmodel/asset_integrity/assessment`` tree,
separated by the path separator.

The script does not reimplement the crack growth integration. Every life comes
from ``inspection_interval`` (which calls ``paris_law_life`` and
``stress_intensity_factor``). The closed-form Paris integral is used only as
the comparator of the check, never as a result.

Outputs: CSV files and one PNG in ``outputs/`` beside this script. The script
exits with status 1 if the closed-form check fails.
"""

from __future__ import annotations

import csv
import hashlib
import math
import os
import platform
import sys
import time
from multiprocessing import Pool
from pathlib import Path

import numpy as np
import pandas as pd
import scipy
from scipy import stats
from scipy.stats.mstats import hdquantiles

HERE = Path(__file__).resolve().parent
OUT = HERE / "outputs"

_MODULE_PATH = os.environ.get("FCG_MODULE_PATH", "")
if _MODULE_PATH:
    for _p in reversed(_MODULE_PATH.split(os.pathsep)):
        sys.path.insert(0, _p)
    import crack_growth as _cg  # the copy named by FCG_MODULE_PATH
else:
    from digitalmodel.fatigue import crack_growth as _cg

inspection_interval = _cg.inspection_interval
paris_law_life = _cg.paris_law_life
stress_intensity_factor = _cg.stress_intensity_factor

# --------------------------------------------------------------------------
# Inputs. Each value is sourced or marked ASSUMED; README.md gives the detail.
# --------------------------------------------------------------------------
N_PER_MM32_PER_MPA_SQRT_M = math.sqrt(1000.0)  # 1 MPa sqrt(m) = 31.6228 N/mm^(3/2)

BASE = {
    # geometry
    "od_mm": 273.1,              # NPS 10 pipe outside diameter (standard size)
    "wt_mm": 25.4,               # ASSUMED wall thickness
    "a_crit_frac": 0.5,          # ASSUMED critical depth as a fraction of the wall
    # Paris law, steels in a marine environment, free corrosion, R >= 0.5, stage A
    "A_mean_Nmm": 5.37e-14,      # mm/cycle, DeltaK in N/mm^(3/2): mean curve
    "m": 3.42,
    "sd_log10_C": 0.2528,        # ASSUMED; not taken from a source read for this study
    "threshold": 0.0,            # MPa sqrt(m): no threshold credited
    "Y": 1.12,                   # constant; the module's "surface" option
    # stress range
    "stress_median_MPa": 15.0,   # ASSUMED equivalent constant-amplitude range
    "stress_cov": 0.10,          # ASSUMED
    "cycles_per_year": 5.0e6,    # ASSUMED
    # initial flaw depth from the probability of detection curve
    "pod_x0_mm": 0.40,           # ASSUMED
    "pod_b": 1.43,               # ASSUMED
    "a0_min_mm": 0.10,           # ASSUMED lower bound
    "a0_max_mm": 3.0,            # ASSUMED upper bound (found by volumetric inspection)
    # in-service inspection
    "a_det_mm": 3.0,             # ASSUMED detectable depth in service
    "safety_factor": 2.0,        # default of inspection_interval()
}

SEED = 20261201
N_MC = 50_000
N_SENS = 10_000          # samples of each sensitivity run (common random numbers)
N_SENS_SCALE = 1_000     # samples for inputs that scale every life by one factor
CONVERGENCE_N = [500, 1_000, 2_000, 5_000, 10_000, 20_000, 50_000]
PERTURBATIONS = [-0.05, -0.01, 0.01, 0.05]
WORKERS = max(1, min(30, (os.cpu_count() or 2) - 2))

# Tolerances of the closed-form check, fixed before the first run.
TOL_CF1 = 1.0e-3
TOL_CF2 = 5.0e-3


def c_si(p):
    """Median Paris C in m/cycle with DeltaK in MPa sqrt(m)."""
    return p["A_mean_Nmm"] * 1.0e-3 * N_PER_MM32_PER_MPA_SQRT_M ** p["m"]


def a_crit_m(p):
    return p["a_crit_frac"] * p["wt_mm"] * 1.0e-3


def pod(a_mm, x0, b):
    """Probability of detection, log-logistic form: 1 - 1/(1 + (a/x0)^b)."""
    return 1.0 - 1.0 / (1.0 + (a_mm / x0) ** b)


def pod_inverse(u, x0, b):
    return x0 * (u / (1.0 - u)) ** (1.0 / b)


def draw_uniforms(n, seed=SEED):
    """One set of random numbers, reused by every sensitivity run."""
    rng = np.random.default_rng(seed)
    return rng.random(n), rng.standard_normal(n), rng.standard_normal(n)


def sample_inputs(p, u_a, z_c, z_s):
    """Map the random numbers to initial depth (m), C and stress range (MPa)."""
    lo = pod(p["a0_min_mm"], p["pod_x0_mm"], p["pod_b"])
    hi = pod(p["a0_max_mm"], p["pod_x0_mm"], p["pod_b"])
    a0_mm = pod_inverse(lo + u_a * (hi - lo), p["pod_x0_mm"], p["pod_b"])
    c = c_si(p) * 10.0 ** (p["sd_log10_C"] * z_c)
    sd_ln_s = math.sqrt(math.log(1.0 + p["stress_cov"] ** 2))
    s = p["stress_median_MPa"] * np.exp(sd_ln_s * z_s)
    return a0_mm * 1.0e-3, c, s


def one_weld(args):
    """Total life, detectable life and interval (cycles) for one weld.

    Y enters only through the product Y * stress range, and
    inspection_interval() fixes Y = 1.12, so another Y is applied by scaling
    the stress range by Y / 1.12. A flaw already deeper than the detectable
    depth is detectable from the start.
    """
    c, m, s, a0, a_crit, a_det, y, sf = args
    res = inspection_interval(
        float(c), float(m), float(s * y / 1.12), float(a0), float(a_crit),
        float(max(a_det, a0)), geometry="surface", safety_factor=float(sf),
    )
    return res["total_life"], res["detectable_life"], res["inspection_interval"]


def run_welds(p, a0, c, s, pool):
    args = [
        (c[i], p["m"], s[i], a0[i], a_crit_m(p), p["a_det_mm"] * 1.0e-3, p["Y"],
         p["safety_factor"])
        for i in range(len(a0))
    ]
    out = np.array(pool.map(one_weld, args, chunksize=200))
    return out[:, 0], out[:, 1], out[:, 2]


def closed_form_life(c, m, y, s, a_i, a_c):
    """Paris integral for constant Y and m != 2. Comparator only."""
    e = 1.0 - m / 2.0
    return (a_i ** e - a_c ** e) / ((m / 2.0 - 1.0) * c * (y * s * math.sqrt(math.pi)) ** m)


def quantiles(x):
    return {"B50": float(np.quantile(x, 0.50)), "B10": float(np.quantile(x, 0.10)),
            "B1": float(np.quantile(x, 0.01))}


def smooth_quantiles(x):
    """Harrell-Davis quantile estimates, used for the sensitivity runs only.

    A plain sample quantile follows one weld of the sample, so its response to a
    1 % change of a scatter input is that weld's response. The Harrell-Davis
    estimate is a weighted mean of the order statistics around the quantile and
    responds as the neighbourhood does.
    """
    q = hdquantiles(np.asarray(x, dtype=float), prob=[0.50, 0.10, 0.01])
    return {"B50": float(q[0]), "B10": float(q[1]), "B1": float(q[2])}


def quantile_ci(x_sorted, prob, z=1.959964):
    """95 % interval of a sample quantile from binomial order statistics."""
    n = len(x_sorted)
    half = z * math.sqrt(n * prob * (1.0 - prob))
    lo = max(0, int(math.floor(n * prob - half)) - 1)
    hi = min(n - 1, int(math.ceil(n * prob + half)) - 1)
    return float(x_sorted[lo]), float(x_sorted[hi])


def write_csv(name, header, rows):
    OUT.mkdir(exist_ok=True)
    with open(OUT / name, "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(header)
        w.writerows(rows)


def sha256(path):
    return hashlib.sha256(Path(path).read_bytes()).hexdigest()


def main():
    t0 = time.time()
    p = dict(BASE)
    cpy = p["cycles_per_year"]
    c_med = c_si(p)
    a_c = a_crit_m(p)
    lo = pod(p["a0_min_mm"], p["pod_x0_mm"], p["pod_b"])
    hi = pod(p["a0_max_mm"], p["pod_x0_mm"], p["pod_b"])
    a0_med_mm = pod_inverse(lo + 0.5 * (hi - lo), p["pod_x0_mm"], p["pod_b"])

    # ---- inputs table -----------------------------------------------------
    write_csv("inputs.csv", ["row", "item", "value", "unit", "status"], [
        ["I01", "Outside diameter", p["od_mm"], "mm", "standard pipe size NPS 10"],
        ["I02", "Wall thickness", p["wt_mm"], "mm", "ASSUMED"],
        ["I03", "Critical crack depth (half the wall)", a_c * 1e3, "mm", "ASSUMED"],
        ["I04", "Paris A, mean curve (mm/cycle, N/mm^3/2)", p["A_mean_Nmm"], "-",
         "BS 7910:2019 value as quoted by TWI; ASSUMED until confirmed"],
        ["I05", "Paris m", p["m"], "-", "BS 7910:2019 value as quoted by TWI; ASSUMED until confirmed"],
        ["I06", "Paris C, median (m/cycle, MPa sqrt(m))", f"{c_med:.6e}", "-", "converted from I04 and I05"],
        ["I07", "Standard deviation of log10 C", p["sd_log10_C"], "-", "ASSUMED"],
        ["I08", "Threshold DeltaK credited", p["threshold"], "MPa sqrt(m)", "none credited"],
        ["I09", "Geometry factor Y (constant)", p["Y"], "-", "module 'surface' option; ASSUMED constant"],
        ["I10", "Equivalent stress range, median", p["stress_median_MPa"], "MPa", "ASSUMED"],
        ["I11", "Stress range coefficient of variation", p["stress_cov"], "-", "ASSUMED"],
        ["I12", "Stress cycles per year", f"{cpy:.3e}", "1/year", "ASSUMED"],
        ["I13", "POD curve X0", p["pod_x0_mm"], "mm", "ASSUMED"],
        ["I14", "POD curve b", p["pod_b"], "-", "ASSUMED"],
        ["I15", "Initial flaw depth, lower bound", p["a0_min_mm"], "mm", "ASSUMED"],
        ["I16", "Initial flaw depth, upper bound", p["a0_max_mm"], "mm", "ASSUMED"],
        ["I17", "Initial flaw depth, median of the truncated curve", f"{a0_med_mm:.4f}", "mm", "derived from I13 to I16"],
        ["I18", "Detectable depth in service", p["a_det_mm"], "mm", "ASSUMED"],
        ["I19", "Safety factor on the detectable life", p["safety_factor"], "-", "default of inspection_interval()"],
        ["I20", "Monte Carlo samples", N_MC, "-", "set for this study"],
        ["I21", "Random seed", SEED, "-", "set for this study"],
        ["I22", "Samples of each sensitivity run", N_SENS, "-", "set for this study"],
        ["I25", "Samples of a sensitivity run for an input that scales every life by one factor",
         N_SENS_SCALE, "-", "set for this study"],
        ["I23", "POD at the lower bound", f"{lo:.4f}", "-", "derived"],
        ["I24", "POD at the upper bound", f"{hi:.4f}", "-", "derived"],
    ])

    # ---- CF-1: one deterministic paris_law_life case against the closed form
    s_med = p["stress_median_MPa"]
    a0_med = a0_med_mm * 1e-3

    def dk(a):
        return stress_intensity_factor(s_med, a, geometry="surface")

    n_code, _ = paris_law_life(c_med, p["m"], dk, a0_med, a_c)
    n_cf = closed_form_life(c_med, p["m"], p["Y"], s_med, a0_med, a_c)
    cf1 = n_code / n_cf - 1.0
    base_res = inspection_interval(c_med, p["m"], s_med, a0_med, a_c, p["a_det_mm"] * 1e-3,
                                   geometry="surface", safety_factor=p["safety_factor"])

    with Pool(WORKERS) as pool:
        # ---- Monte Carlo ---------------------------------------------------
        u_a, z_c, z_s = draw_uniforms(N_MC)
        a0, c, s = sample_inputs(p, u_a, z_c, z_s)
        life, det, interval = run_welds(p, a0, c, s, pool)

        # ---- CF-2: every Monte Carlo life against the closed form ----------
        cf_all = np.array([closed_form_life(c[i], p["m"], p["Y"], s[i], a0[i], a_c)
                           for i in range(N_MC)])
        cf2 = float(np.max(np.abs(life / cf_all - 1.0)))
        cf2_min = float(np.min(life / cf_all - 1.0))

        write_csv("closed_form_check.csv",
                  ["row", "check", "code", "closed_form", "relative_difference", "tolerance", "result"], [
            ["C01", "CF-1 base case life, cycles (paris_law_life against closed form)",
             f"{n_code:.6e}", f"{n_cf:.6e}", f"{cf1:.3e}", f"{TOL_CF1:.1e}",
             "PASS" if abs(cf1) <= TOL_CF1 else "FAIL"],
            ["C02", f"CF-2 largest relative difference over {N_MC} Monte Carlo lives",
             "", "", f"{cf2:.3e}", f"{TOL_CF2:.1e}", "PASS" if cf2 <= TOL_CF2 else "FAIL"],
            ["C03", "CF-3 smallest signed difference over the Monte Carlo lives (code minus closed form, relative)",
             "", "", f"{cf2_min:.3e}", "", "observation"],
            ["C04", "Base case: total life from inspection_interval(), cycles",
             f"{base_res['total_life']:.6e}", f"{n_cf:.6e}",
             f"{base_res['total_life'] / n_cf - 1.0:.3e}", f"{TOL_CF1:.1e}",
             "PASS" if abs(base_res['total_life'] / n_cf - 1.0) <= TOL_CF1 else "FAIL"],
        ])

        life_y = life / cpy
        det_y = det / cpy
        int_y = interval / cpy
        order = np.sort(life_y)

        # ---- fits ----------------------------------------------------------
        ln = np.log(life_y)
        mu, sig = float(ln.mean()), float(ln.std(ddof=0))            # lognormal MLE
        k_w, _, lam_w = stats.weibull_min.fit(life_y, floc=0)        # Weibull MLE
        emp = quantiles(life_y)
        probs = {"B50": 0.50, "B10": 0.10, "B1": 0.01}
        fit_rows = []
        for i, (key, pr) in enumerate(probs.items(), start=1):
            ln_q = math.exp(mu + sig * stats.norm.ppf(pr))
            wb_q = lam_w * (-math.log(1.0 - pr)) ** (1.0 / k_w)
            ci = quantile_ci(order, pr)
            fit_rows.append([f"F0{i}", key, pr, f"{emp[key]:.4f}", f"{ci[0]:.4f}", f"{ci[1]:.4f}",
                             f"{ln_q:.4f}", f"{100 * (ln_q / emp[key] - 1):.2f}",
                             f"{wb_q:.4f}", f"{100 * (wb_q / emp[key] - 1):.2f}",
                             f"{100 * (wb_q / ln_q - 1):.2f}"])
        write_csv("life_fits.csv",
                  ["row", "level", "probability", "sample_years", "sample_ci95_low_years",
                   "sample_ci95_high_years", "lognormal_years", "lognormal_vs_sample_pct",
                   "weibull_years", "weibull_vs_sample_pct", "weibull_vs_lognormal_pct"], fit_rows)
        ks_ln = stats.kstest(life_y, "lognorm", args=(sig, 0, math.exp(mu))).statistic
        ks_wb = stats.kstest(life_y, "weibull_min", args=(k_w, 0, lam_w)).statistic
        ll_ln = float(np.sum(stats.lognorm.logpdf(life_y, sig, 0, math.exp(mu))))
        ll_wb = float(np.sum(stats.weibull_min.logpdf(life_y, k_w, 0, lam_w)))
        write_csv("fit_parameters.csv", ["row", "item", "value", "unit"], [
            ["P01", "Lognormal: mean of ln(life in years)", f"{mu:.5f}", "-"],
            ["P02", "Lognormal: standard deviation of ln(life)", f"{sig:.5f}", "-"],
            ["P03", "Weibull shape", f"{k_w:.5f}", "-"],
            ["P04", "Weibull scale", f"{lam_w:.4f}", "years"],
            ["P05", "Kolmogorov-Smirnov distance, lognormal", f"{ks_ln:.5f}", "-"],
            ["P06", "Kolmogorov-Smirnov distance, Weibull", f"{ks_wb:.5f}", "-"],
            ["P07", "Log-likelihood, lognormal", f"{ll_ln:.1f}", "-"],
            ["P08", "Log-likelihood, Weibull", f"{ll_wb:.1f}", "-"],
            ["P09", "Sample mean life", f"{life_y.mean():.4f}", "years"],
            ["P10", "Sample shortest life", f"{life_y.min():.4f}", "years"],
            ["P11", "Sample longest life", f"{life_y.max():.4f}", "years"],
            ["P12", "Ratio of median life to B1 life (sample)", f"{emp['B50'] / emp['B1']:.3f}", "-"],
            ["P13", "Ratio of median life to B10 life (sample)", f"{emp['B50'] / emp['B10']:.3f}", "-"],
            ["P14", "Base case total life (median inputs), inspection_interval()",
             f"{base_res['total_life'] / cpy:.4f}", "years"],
            ["P15", "Base case detectable life (median inputs)", f"{base_res['detectable_life'] / cpy:.4f}", "years"],
            ["P16", "Base case inspection interval (median inputs)",
             f"{base_res['inspection_interval'] / cpy:.4f}", "years"],
            ["P17", "Base case total life (median inputs)", f"{base_res['total_life']:.6e}", "cycles"],
            ["P18", "Median life, sample", f"{emp['B50'] * cpy:.6e}", "cycles"],
            ["P19", "B10 life, sample", f"{emp['B10'] * cpy:.6e}", "cycles"],
            ["P20", "B1 life, sample", f"{emp['B1'] * cpy:.6e}", "cycles"],
        ])

        # ---- convergence ---------------------------------------------------
        conv = []
        for i, n in enumerate(CONVERGENCE_N, start=1):
            q = quantiles(life_y[:n])
            srt = np.sort(life_y[:n])
            ci1 = quantile_ci(srt, 0.01)
            conv.append([f"V0{i}", n, f"{q['B50']:.4f}", f"{q['B10']:.4f}", f"{q['B1']:.4f}",
                         f"{ci1[0]:.4f}", f"{ci1[1]:.4f}",
                         f"{100 * (q['B50'] / emp['B50'] - 1):.2f}",
                         f"{100 * (q['B10'] / emp['B10'] - 1):.2f}",
                         f"{100 * (q['B1'] / emp['B1'] - 1):.2f}"])
        write_csv("convergence.csv",
                  ["row", "samples", "median_years", "B10_years", "B1_years", "B1_ci95_low_years",
                   "B1_ci95_high_years", "median_vs_full_pct", "B10_vs_full_pct", "B1_vs_full_pct"], conv)

        # ---- the decision: inspection interval ------------------------------
        iq = quantiles(int_y)
        dq = quantiles(det_y)
        dec = []
        for i, key in enumerate(["B50", "B10", "B1"], start=1):
            share = float(np.mean(det_y < iq[key]))
            count = int(np.sum(det_y < iq[key]))
            dec.append([f"D0{i}", key, f"{emp[key]:.4f}", f"{dq[key]:.4f}", f"{iq[key]:.4f}",
                        f"{iq['B50'] - iq[key]:.4f}", f"{100 * (1 - iq[key] / iq['B50']):.2f}",
                        f"{100 * share:.3f}", count])
        write_csv("inspection_decision.csv",
                  ["row", "basis", "total_life_years", "detectable_life_years", "interval_years",
                   "earlier_than_median_basis_years", "earlier_than_median_basis_pct",
                   "welds_with_detectable_life_below_interval_pct",
                   "welds_with_detectable_life_below_interval_count"], dec)

        # ---- quantile table and a thinned sample for plotting ---------------
        qs = np.concatenate([[0.001, 0.002, 0.005], np.arange(0.01, 1.0, 0.01), [0.995, 0.998, 0.999]])
        write_csv("life_quantiles.csv",
                  ["probability", "life_years_sample", "life_years_lognormal", "life_years_weibull",
                   "interval_years_sample"],
                  [[f"{q:.3f}", f"{np.quantile(life_y, q):.4f}",
                    f"{math.exp(mu + sig * stats.norm.ppf(q)):.4f}",
                    f"{lam_w * (-math.log(1 - q)) ** (1 / k_w):.4f}",
                    f"{np.quantile(int_y, q):.4f}"] for q in qs])
        write_csv("sample_first_1000.csv",
                  ["weld", "a0_mm", "C_m_per_cycle", "stress_range_MPa", "total_life_years",
                   "detectable_life_years", "interval_years"],
                  [[i + 1, f"{a0[i] * 1e3:.4f}", f"{c[i]:.4e}", f"{s[i]:.3f}", f"{life_y[i]:.3f}",
                    f"{det_y[i]:.3f}", f"{int_y[i]:.3f}"] for i in range(1000)])

        # ---- sensitivity: one input at a time, common random numbers --------
        def outputs(pp, n):
            a0_, c_, s_ = sample_inputs(pp, u_a[:n], z_c[:n], z_s[:n])
            l_, d_, i_ = run_welds(pp, a0_, c_, s_, pool)
            ql = smooth_quantiles(l_ / pp["cycles_per_year"])
            qi = smooth_quantiles(i_ / pp["cycles_per_year"])
            return [ql["B50"], ql["B10"], ql["B1"], qi["B50"], qi["B10"], qi["B1"]]

        # These inputs multiply every life, or every interval, by one factor, so the
        # percent change does not depend on the sample: a small sample is enough.
        scale_only = {"stress_median_MPa", "A_mean_Nmm", "Y", "a_det_mm", "cycles_per_year",
                      "safety_factor"}
        ref = {N_SENS: outputs(p, N_SENS), N_SENS_SCALE: outputs(p, N_SENS_SCALE)}
        sens_inputs = [
            ("S01", "Equivalent stress range, median", "stress_median_MPa"),
            ("S02", "Stress range coefficient of variation", "stress_cov"),
            ("S03", "Paris C, median", "A_mean_Nmm"),
            ("S04", "Standard deviation of log10 C", "sd_log10_C"),
            ("S05", "Paris m (C held in MPa sqrt(m) and m/cycle)", "m"),
            ("S06", "Geometry factor Y", "Y"),
            ("S07", "POD curve X0", "pod_x0_mm"),
            ("S08", "POD curve b", "pod_b"),
            ("S09", "Initial flaw depth, lower bound", "a0_min_mm"),
            ("S10", "Initial flaw depth, upper bound", "a0_max_mm"),
            ("S11", "Detectable depth in service", "a_det_mm"),
            ("S12", "Wall thickness (critical depth is half of it)", "wt_mm"),
            ("S13", "Stress cycles per year", "cycles_per_year"),
            ("S14", "Safety factor on the detectable life", "safety_factor"),
        ]
        names = ["median_life", "B10_life", "B1_life", "median_interval", "B10_interval", "B1_interval"]
        sens_rows = []
        for sid, label, key in sens_inputs:
            for d in PERTURBATIONS:
                pp = dict(p)
                pp[key] = p[key] * (1.0 + d)
                if key == "m":
                    # keep C fixed in MPa sqrt(m) units while m changes
                    pp["A_mean_Nmm"] = c_med / (1.0e-3 * N_PER_MM32_PER_MPA_SQRT_M ** pp["m"])
                n_run = N_SENS_SCALE if key in scale_only else N_SENS
                o = outputs(pp, n_run)
                chg = [100.0 * (o[j] / ref[n_run][j] - 1.0) for j in range(6)]
                sens_rows.append([f"{sid}{'abcd'[PERTURBATIONS.index(d)]}", label, f"{100 * d:+.0f}", n_run]
                                 + [f"{v:.3f}" for v in chg]
                                 + [f"{chg[1] / (100 * d):.3f}", f"{chg[4] / (100 * d):.3f}"])
        write_csv("sensitivity.csv",
                  ["row", "input", "input_change_pct", "samples"] + [f"{n}_change_pct" for n in names]
                  + ["B10_life_factor", "B10_interval_factor"], sens_rows)
        write_csv("sensitivity_reference.csv",
                  ["row", "output", f"value_years_{N_SENS}_welds", f"value_years_{N_SENS_SCALE}_welds"],
                  [[f"R0{j + 1}", names[j], f"{ref[N_SENS][j]:.4f}", f"{ref[N_SENS_SCALE][j]:.4f}"]
                   for j in range(6)])

    # ---- figure for the study page -------------------------------------------
    import matplotlib
    matplotlib.use("Agg")
    import matplotlib.pyplot as plt

    fig, ax = plt.subplots(figsize=(7.5, 4.6), dpi=110)
    pp_ = (np.arange(1, N_MC + 1) - 0.5) / N_MC
    zz = stats.norm.ppf(pp_)
    ax.plot(order, zz, color="#1f4e79", lw=2.2, label=f"Monte Carlo sample ({N_MC:,} welds)")
    grid = np.geomspace(order[0] * 0.6, order[-1], 400)
    ax.plot(grid, stats.norm.ppf(stats.lognorm.cdf(grid, sig, 0, math.exp(mu))), color="#2e8b57",
            lw=1.4, ls="--", label="Lognormal fit")
    ax.plot(grid, stats.norm.ppf(np.clip(stats.weibull_min.cdf(grid, k_w, 0, lam_w), 1e-9, 1 - 1e-9)),
            color="#c0392b", lw=1.4, ls=":", label="Weibull fit")
    ax.set_xscale("log")
    ticks = [0.001, 0.01, 0.10, 0.50, 0.90, 0.99]
    ax.set_yticks(stats.norm.ppf(ticks))
    ax.set_yticklabels(["0.1 %", "1 % (B1)", "10 % (B10)", "50 %", "90 %", "99 %"])
    ax.set_ylim(stats.norm.ppf(0.0005), stats.norm.ppf(0.999))
    ax.set_xlabel("Life to critical crack depth (years)")
    ax.set_ylabel("Share of welds with a shorter life")
    ax.set_title("Girth weld crack growth life: sample against two fits")
    ax.grid(True, which="both", alpha=0.25)
    ax.legend(loc="lower right", frameon=False)
    fig.tight_layout()
    fig.savefig(OUT / "life_distribution.png")
    plt.close(fig)

    # ---- run log -----------------------------------------------------------
    import matplotlib as mpl
    lines = [
        f"script: {Path(__file__).name}",
        f"python: {platform.python_version()}",
        f"numpy: {np.__version__}",
        f"scipy: {scipy.__version__}",
        f"pandas: {pd.__version__}",
        f"matplotlib: {mpl.__version__}",
        f"crack growth module: {Path(_cg.__file__).name} sha256 {sha256(_cg.__file__)}",
        "crack growth module source: digitalmodel commit 510db8275, src/digitalmodel/fatigue/crack_growth.py",
        f"import route: {'FCG_MODULE_PATH copy' if _MODULE_PATH else 'digitalmodel package'}",
        f"seed: {SEED}",
        f"Monte Carlo samples: {N_MC}",
        f"sensitivity samples per run: {N_SENS} ({N_SENS_SCALE} for the scale-only inputs)",
        f"script sha256: {sha256(__file__)}",
        f"closed-form tolerances (fixed before the first run): CF-1 {TOL_CF1:.1e}, CF-2 {TOL_CF2:.1e}",
        f"CF-1 relative difference: {cf1:.3e}",
        f"CF-2 largest relative difference: {cf2:.3e}",
        f"worker processes: {WORKERS} (results do not depend on the count: all random numbers are drawn in the parent process)",
        f"platform: {platform.system()} {platform.machine()}",
        f"wall time, s: {time.time() - t0:.0f}",
    ]
    (OUT / "run_log.txt").write_text("\n".join(lines) + "\n")
    print("\n".join(lines))
    if abs(cf1) > TOL_CF1 or cf2 > TOL_CF2:
        sys.exit("closed-form check failed: see outputs/closed_form_check.csv")


if __name__ == "__main__":
    main()
