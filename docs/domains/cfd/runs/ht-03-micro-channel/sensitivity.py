"""HT-03 one-change sensitivity: each set-up item against the coarse-grid baseline at the same Re.

Runs are made by ``make_case.py`` on the coarse grid (grid uncertainty 0.7 % or less), one switch each:
``tin15`` (inlet at the 15 deg C of the paper's text), ``w243`` (channel 243 instead of 231 um, same pitch),
``const`` (viscosity and conductivity fixed at the inlet). Loss-coefficient variants need no run.

usage: python sensitivity.py <runs folder> <output folder>   (writes sensitivity.json and sensitivity.csv)
"""

from __future__ import annotations

import csv
import json
import math
import operator
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import make_case as mc  # noqa: E402
import reduce as rd  # noqa: E402
from digitalmodel.common.validate import finite, finite_values, non_negative, positive  # noqa: E402

VARIANTS = {"tin15": "inlet temperature 15 deg C (paper's text) instead of 17.0 / 16.4 / 14.6",
            "w243": "channel width 243 um (+5 %) at the same pitch",
            "const": "viscosity and conductivity constant at the inlet temperature"}
# Loss coefficients in the paper's Eqs. 19-22 with plenum velocities neglected: total = (Kc2 + Ke2) rho u^2 / 2
LOSSES = {"paper_k1": (1.0, 1.0), "sharp_kc05": (0.5, 1.0), "none": (None, None)}


def case_result(case: Path, expected_re: int, variant: str) -> dict:
    """Read a coarse case directory for a listed integer Re and baseline or one named switch.

    Require the nominal heater power, corresponding inlet, width, property model,
    speed and flow, positive pressure and integer steps, four finite thermocouple
    readings, finite heat balance and nonnegative temperature and pressure drift.
    """
    positive("expected_re", expected_re)
    expected_re = operator.index(expected_re)
    if expected_re not in mc.FLOWS or not isinstance(variant, str) or variant not in ("baseline", *VARIANTS):
        raise ValueError(f"unknown HT-03 operating point or variant for {case}")
    s = json.loads((case / "case_setup.json").read_text(encoding="utf-8"))
    re = positive("Re", s.get("Re"))
    if (re != expected_re or s.get("grid") != "coarse"
            or positive("refinement", s.get("refinement")) != mc.GRIDS["coarse"]):
        raise ValueError(f"{case} requires Re {expected_re} on the coarse grid")
    if finite("power_W", s.get("power_W")) != mc.Q_EFF * mc.AREA_TOP:
        raise ValueError(f"{case} requires the baseline heater power")
    # Original coarse baselines predate both switch fields (see results/runs.json).
    if variant == "baseline" and "channel_width_um" not in s and "constant_properties" not in s:
        s.update(channel_width_um=231.0, constant_properties=False)
    width = positive("channel_width_um", s.get("channel_width_um"))
    inlet = finite("T_in_C", s.get("T_in_C"))
    expected_width = 243.0 if variant == "w243" else 231.0
    expected_inlet = 15.0 if variant == "tin15" else mc.FLOWS[expected_re]
    if (not math.isclose(width, expected_width, rel_tol=1e-12) or inlet != expected_inlet
            or s.get("constant_properties") is not (variant == "const")):
        raise ValueError(f"{case} settings do not match {variant} at Re {expected_re}")
    u = positive("u_in", s["u_in"])
    flow = positive("flow_ml_min", s["flow_ml_min"])
    mc.set_channel_width(width * 1e-6)
    try:
        # Eq. 2 uses inlet viscosity. Speed and volume flow change with the switch.
        expected_u = expected_re * mc.mu(inlet + 273.15) / (mc.RHO * mc.D_H)
        expected_flow = expected_u * mc.N_CH * 2 * mc.W_CH * mc.H_CH * 6e7
        if not math.isclose(u, expected_u) or not math.isclose(flow, expected_flow):
            raise ValueError(f"{case} speed or flow does not match Re {expected_re}")
        r = rd.reduce_case(case)
    finally:
        mc.set_channel_width(231e-6)
    meas = rd.MEASURED[re]["dp"] * 1e5
    for key in ("rise_K", "rise_error_pct"):
        values = finite_values(key, r[key])
        if values.shape != (len(rd.MEASURED[re]["rise"]),):
            raise ValueError(f"{case} needs a value for every thermocouple in {key}")
        r[key] = values.tolist()
    pressure = positive("dp_channel_Pa", r["dp_channel_Pa"])
    balance = finite("heat_balance_pct", r["heat_balance_pct"])
    positive("iterations", r["iterations"])
    drift = r["drift_last_100_iterations"]
    out = {"Re": expected_re, "T_in_C": inlet, "width_um": width,
           "constant_properties": s["constant_properties"], "flow_ml_min": flow,
           "rise_K": r["rise_K"], "rise_error_pct": r["rise_error_pct"], "dp_channel_Pa": pressure,
           "heat_balance_pct": balance, "iterations": operator.index(r["iterations"]),
           "drift": {key: non_negative(key, drift[key]) for key in ("rise_K", "dp_pct")}}
    for name, (kc, ke) in LOSSES.items():
        loss = 0.0 if kc is None else 0.5 * (kc + ke) * mc.RHO * u**2
        out[f"dp_error_pct_{name}"] = 100 * ((pressure + loss) / meas - 1)
    return out


def main(runs: Path, out: Path) -> dict:
    """Reduce finished cases in a runs directory with at least one finished baseline.

    Both paths are directories. Missing and unfinished variants are optional.
    Match each finished case to its baseline before calculating changes or opening reports.
    """
    if not runs.is_dir():
        raise FileNotFoundError(f"HT-03 runs directory not found: {runs}")
    rows = []
    for re in mc.FLOWS:
        base = runs / f"re{re}_coarse"
        m = base / "manifest.json"
        if not m.is_file() or json.loads(m.read_text(encoding="utf-8"))["finished"] is not True:
            continue
        b = case_result(base, re, "baseline")
        rows.append({"variant": "baseline", **b})
        for v in VARIANTS:
            case = runs / f"sens_{v}_re{re}"
            m = case / "manifest.json"
            if m.is_file() and json.loads(m.read_text(encoding="utf-8"))["finished"] is True:
                r = case_result(case, re, v)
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
