"""Extract mean Cd and Strouhal number from the cylinder forceCoeffs history.

Usage: ``analyze_cyl.py [CASE] [OUT] [--columns MAP]``. The column map is
required, from ``--columns`` or ``CASE/force_columns.json`` (issue #4350);
see ``cylinder_force_history.py``.
"""
import argparse
import json
from pathlib import Path

import numpy as np

from cylinder_force_history import read_force_history

_trapezoid = getattr(np, "trapezoid", None) or np.trapz

parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
parser.add_argument("case", nargs="?", type=Path, default=Path(__file__).parent)
parser.add_argument("out", nargs="?", type=Path, default=None,
                    help="output directory (default CASE/cyl_results)")
parser.add_argument("--columns", default=None,
                    help="column map, e.g. time,cm,cd,cl or time=0,cd=1,cl=4")
args = parser.parse_args()
CASE = args.case
OUT = args.out if args.out is not None else CASE / "cyl_results"
OUT.mkdir(parents=True, exist_ok=True)
D, U = 1.0, 1.0

t, cd, cl = read_force_history(CASE, args.columns)


def display(value, spec, suffix=""):
    return "unavailable" if value is None else format(value, spec) + suffix


# Developed window: the saturated limit cycle (shedding saturates ~t=120 here).
# Use a fixed start past saturation, falling back to last 25% for short records.
last_quarter = t[0] + 0.75 * (t[-1] - t[0])
t0 = max(115.0, last_quarter)
window_basis = "developed"
m = t >= t0
if len(np.unique(t[m])) < 2:
    t0 = last_quarter
    window_basis = "last_quarter_fallback"
    m = t >= t0
tw, cdw, clw = t[m], cd[m], cl[m]
if len(tw) < 2 or tw[-1] <= tw[0]:
    raise ValueError("insufficient force history: sampling window needs two distinct times")
t0 = tw[0]  # First sample actually used by the integration and plots.

# Time-weighted mean for variable solver steps; the window is not period-aligned.
mean_cd = float(_trapezoid(cdw, tw) / (tw[-1] - tw[0]))
cd_amp = float((cdw.max() - cdw.min()) / 2)
cl_amp = float((clw.max() - clw.min()) / 2)

# Strouhal: shedding period from Cl up-crossings (high resolution for a clean
# limit cycle) — the FFT bin width over a short window is too coarse. FFT kept
# as a cross-check.
clc = clw - clw.mean()
up = np.where((clc[:-1] < 0) & (clc[1:] >= 0))[0]
# linear-interpolate each zero-crossing time
tcross = np.array(
    [tw[i] - clc[i] * (tw[i + 1] - tw[i]) / (clc[i + 1] - clc[i]) for i in up]
)
n_periods = max(0, len(tcross) - 1)
period = fpeak = strouhal = None
if n_periods:
    period = float(np.mean(np.diff(tcross)))
    fpeak = 1.0 / period
    strouhal = fpeak * D / U

# FFT cross-check
fft_st = None
if clw.min() != clw.max():
    tu = np.linspace(tw[0], tw[-1], 8192)
    clu = np.interp(tu, tw, clc)
    freq = np.fft.rfftfreq(len(tu), d=(tu[1] - tu[0]))
    amp = np.abs(np.fft.rfft(clu * np.hanning(len(clu))))
    fft_st = float(freq[1 + np.argmax(amp[1:])]) * D / U

res = {
    "t_start": float(t[0]), "t_end": float(t[-1]), "n_samples": int(len(t)),
    "window_start": float(t0), "window_basis": window_basis,
    "mean_cd": mean_cd, "cd_amp": cd_amp, "cl_amp": cl_amp,
    "strouhal": strouhal, "shedding_freq": fpeak, "period": period,
    "n_periods_sampled": int(n_periods), "fft_strouhal": fft_st,
    "ref_cd": 1.35, "ref_cd_range": [1.33, 1.37],
    "ref_strouhal": 0.164, "ref_strouhal_range": [0.160, 0.167],
    "cd_err_pct": 100 * (mean_cd - 1.35) / 1.35,
    "st_err_pct": 100 * (strouhal - 0.164) / 0.164 if strouhal is not None else None,
}
(OUT / "results.json").write_text(json.dumps(res, indent=2, allow_nan=False))

# time-history figure
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

fig, ax = plt.subplots(2, 1, figsize=(8, 5.2), sharex=True)
ax[0].plot(t, cd, lw=0.8, color="#c0392b"); ax[0].axhline(1.35, ls="--", color="k", lw=1, label="Williamson Cd=1.35")
ax[0].axvspan(t0, t[-1], color="#0b6e99", alpha=0.08, label="sampling window")
ax[0].set_ylabel("Cd"); ax[0].legend(fontsize=8); ax[0].grid(alpha=0.3)
ax[1].plot(t, cl, lw=0.8, color="#0b6e99")
ax[1].axvspan(t0, t[-1], color="#0b6e99", alpha=0.08)
ax[1].set_ylabel("Cl"); ax[1].set_xlabel("time"); ax[1].grid(alpha=0.3)
ax[0].set_title(f"Cylinder Re=100: mean Cd={mean_cd:.3f}, St={display(strouhal, '.3f')}")
fig.tight_layout(); fig.savefig(OUT / "force_history.png", dpi=130); plt.close(fig)

print(f"mean_cd={mean_cd:.3f} (ref 1.33-1.37, err {res['cd_err_pct']:+.1f}%)")
print(f"strouhal={display(strouhal, '.4f')} (zero-cross, {n_periods} periods) "
      f"(ref 0.164, err {display(res['st_err_pct'], '+.1f', '%')})")
print(f"  FFT cross-check St={display(fft_st, '.4f')}  period={display(period, '.3f')}")
print(f"cl_amp={cl_amp:.3f}  cd_amp={cd_amp:.4f}  window={window_basis} t={t0:.1f}-{t[-1]:.1f}  n={len(t)}")
