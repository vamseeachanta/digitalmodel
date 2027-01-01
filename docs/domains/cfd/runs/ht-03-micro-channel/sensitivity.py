"""HT-03 one-change sensitivity: each set-up item against the coarse-grid baseline at the same Re.

Runs are made by ``make_case.py`` on the coarse grid (grid uncertainty 0.7 % or less), one switch each:
``tin15`` (inlet at the 15 deg C of the paper's text), ``w243`` (channel 243 instead of 231 um, same pitch),
``const`` (viscosity and conductivity fixed at the inlet). Loss-coefficient variants need no run.

usage: python sensitivity.py <runs folder> <output folder>   (writes sensitivity.json and sensitivity.csv)
"""

from __future__ import annotations

import csv
import json
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import make_case as mc  # noqa: E402
import reduce as rd  # noqa: E402
from digitalmodel.common.validate import finite, finite_values, positive  # noqa: E402

VARIANTS = {"tin15": "inlet temperature 15 deg C (paper's text) instead of 17.0 / 16.4 / 14.6",
            "w243": "channel width 243 um (+5 %) at the same pitch",
            "const": "viscosity and conductivity constant at the inlet temperature"}
# Loss coefficients in the paper's Eqs. 19-22 with plenum velocities neglected: total = (Kc2 + Ke2) rho u^2 / 2
LOSSES = {"paper_k1": (1.0, 1.0), "sharp_kc05": (0.5, 1.0), "none": (None, None)}


def case_result(case: Path) -> dict:
    """Read a case with positive flow, width and pressure drop and four finite thermocouple readings."""
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    re = positive("Re", s["Re"])
    if re not in mc.FLOWS:
        raise ValueError(f"unknown Re in {case}")
    width = positive("channel_width_um", s.get("channel_width_um", 231.0))
    u = positive("u_in", s["u_in"])
    finite("T_in_C", s["T_in_C"])
    positive("flow_ml_min", s["flow_ml_min"])
    if not isinstance(s.get("constant_properties", False), bool):
        raise TypeError("constant_properties must be a boolean")
    mc.set_channel_width(width * 1e-6)
    try:
        r = rd.reduce_case(case)
    finally:
        mc.set_channel_width(231e-6)
    meas = rd.MEASURED[re]["dp"] * 1e5
    for key in ("rise_K", "rise_error_pct"):
        values = finite_values(key, r[key])
        if values.shape != (len(rd.MEASURED[re]["rise"]),):
            raise ValueError(f"{case} needs a value for every thermocouple in {key}")
        r[key] = values.tolist()
    positive("dp_channel_Pa", r["dp_channel_Pa"])
    finite("heat_balance_pct", r["heat_balance_pct"])
    positive("iterations", r["iterations"])
    out = {"Re": s["Re"], "T_in_C": s["T_in_C"], "width_um": width,
           "constant_properties": s.get("constant_properties", False), "flow_ml_min": s["flow_ml_min"],
           "rise_K": r["rise_K"], "rise_error_pct": r["rise_error_pct"], "dp_channel_Pa": r["dp_channel_Pa"],
           "heat_balance_pct": r["heat_balance_pct"], "iterations": r["iterations"], "drift": r["drift_last_100_iterations"]}
    for name, (kc, ke) in LOSSES.items():
        loss = 0.0 if kc is None else 0.5 * (kc + ke) * mc.RHO * u**2
        out[f"dp_error_pct_{name}"] = 100 * ((r["dp_channel_Pa"] + loss) / meas - 1)
    return out


def main(runs: Path, out: Path) -> dict:
    """Reduce finished cases in a runs directory with at least one finished baseline.

    Missing and unfinished variants are optional. Validate all rows before opening either report.
    """
    if not runs.is_dir():
        raise FileNotFoundError(f"HT-03 runs directory not found: {runs}")
    rows = []
    for re in mc.FLOWS:
        base = runs / f"re{re}_coarse"
        m = base / "manifest.json"
        if not m.is_file() or json.loads(m.read_text(encoding="utf-8"))["finished"] is not True:
            continue
        b = case_result(base)
        rows.append({"variant": "baseline", **b})
        for v in VARIANTS:
            case = runs / f"sens_{v}_re{re}"
            m = case / "manifest.json"
            if m.is_file() and json.loads(m.read_text(encoding="utf-8"))["finished"] is True:
                r = case_result(case)
                r["change_dp_channel_pct"] = 100 * (r["dp_channel_Pa"] / b["dp_channel_Pa"] - 1)
                r["change_rise_pct"] = [100 * (a / c - 1) for a, c in zip(r["rise_K"], b["rise_K"])]
                rows.append({"variant": v, **r})
    if not rows:
        raise ValueError(f"no finished HT-03 coarse baselines in {runs}")
    res = {"case": "HT-03", "grid": "coarse", "variants": VARIANTS,
           "loss_models": {k: {"Kc2": v[0], "Ke2": v[1]} for k, v in LOSSES.items()}, "runs": rows}
    report = json.dumps(res, indent=1, allow_nan=False) + "\n"
    out.mkdir(parents=True, exist_ok=True)
    (out / "sensitivity.json").write_text(report, encoding="utf-8")
    with open(out / "sensitivity.csv", "w", newline="", encoding="utf-8") as f:
        w = csv.writer(f)
        w.writerow(["Re", "variant", "flow_ml_min", "T1_err_pct", "T2_err_pct", "T3_err_pct", "T4_err_pct",
                    "dp_channel_Pa", "dp_err_pct_paper_k1", "dp_err_pct_sharp_kc05", "dp_err_pct_no_losses"])
        for r in rows:
            w.writerow([r["Re"], r["variant"], f"{r['flow_ml_min']:.1f}", *(f"{e:.1f}" for e in r["rise_error_pct"]),
                        f"{r['dp_channel_Pa']:.0f}", f"{r['dp_error_pct_paper_k1']:.1f}",
                        f"{r['dp_error_pct_sharp_kc05']:.1f}", f"{r['dp_error_pct_none']:.1f}"])
    return res


if __name__ == "__main__":
    for r in main(Path(sys.argv[1]), Path(sys.argv[2]))["runs"]:
        print(r["Re"], f"{r['variant']:8s}", f"{r['flow_ml_min']:7.1f}", [round(e, 1) for e in r["rise_error_pct"]],
              round(r["dp_channel_Pa"]), round(r["dp_error_pct_paper_k1"], 1), round(r["dp_error_pct_sharp_kc05"], 1),
              round(r["dp_error_pct_none"], 1), "bal", round(r["heat_balance_pct"], 2))
