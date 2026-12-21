"""Worked examples of docs/domains/cfd/numerical-uncertainty.md, run on the current code (#5416)."""

# docs/domains/cfd/numerical-uncertainty.md Tables 3, 4, 5.
import json
import math
from pathlib import Path
from digitalmodel.verification_uncertainty import (
    fit_power_series,
    least_squares_uncertainty,
    repeat_run_uncertainty,
    validation_statement,
)

DOCUMENT = "docs/domains/cfd/numerical-uncertainty.md"


JBC_POINTS = (25_088_000, 15_482_880, 9_216_000, 5_483_520, 3_354_624)
JBC_CF = (3.2148, 3.2116, 3.2075, 3.2021, 3.1945)
JBC_CT = (4.0957, 4.0991, 4.1015, 4.1060, 4.1099)
KCS_POINTS = (12_444_794, 7_368_997, 3_432_556, 1_902_446, 1_084_560, 642_810)
KCS_CF = (2.8074, 2.8091, 2.8476, 2.8402, 2.8504, 2.8571)
KCS_CT = (3.0632, 3.0708, 3.1253, 3.1482, 3.1710, 3.1901)
size = lambda pts: [n ** (-1 / 3) for n in pts]


def ittc_u(fit, values):
    s = fit.sigma / math.sqrt(len(values))
    return 1.25 * abs(fit.error(1)) + s + abs(values[0] - fit.value(1))


def cases():
    out = []

    def add(label, stated, computed, tol):
        out.append(dict(label=label, stated=stated, computed=computed, tolerance=tol))

    # Table 3 (line 209-220)
    for name, pts, vals, p_w, phi_w, u_w, p_r, phi_r, u_r in [
        (
            "JBC friction",
            JBC_POINTS,
            JBC_CF,
            1.750,
            3.2237,
            0.0114,
            1.750,
            3.2237,
            0.0116,
        ),
        (
            "JBC total",
            JBC_POINTS,
            JBC_CT,
            0.7228,
            4.0733,
            0.0285,
            0.7595,
            4.0747,
            0.0271,
        ),
    ]:
        h = size(pts)
        fw = fit_power_series(h, vals, "p", weighted=True)
        r = least_squares_uncertainty(h, vals)
        dp = 0.0005 if name == "JBC friction" else 0.00005
        add(f"T3 {name} weighted p", p_w, fw.exponents[0], dp)
        add(f"T3 {name} weighted phi0", phi_w, fw.phi0, 5e-5)
        add(f"T3 {name} weighted U", u_w, ittc_u(fw, vals), 5e-5)
        add(f"T3 {name} rules p", p_r, r.order, dp)
        add(f"T3 {name} rules phi0", phi_r, r.fit.phi0, 5e-5)
        add(f"T3 {name} rules U", u_r, r.uncertainty, 5e-5)
    for name, pts, vals, p_w, e_w, u_w, e_r, u_r in [
        ("KCS friction", KCS_POINTS, KCS_CF, -1.206, 0.0898, 0.1187, 0.0856, 0.2686),
        ("KCS total", KCS_POINTS, KCS_CT, -0.0843, 0.1585, 0.2068, 0.1624, 0.5006),
    ]:
        h = size(pts)
        fp = fit_power_series(h, vals, "p", weighted=True)
        f12 = fit_power_series(h, vals, "12", weighted=True)
        r = least_squares_uncertainty(h, vals)
        dp = 0.0005 if name == "KCS friction" else 0.00005
        add(f"T3 {name} weighted p", p_w, fp.exponents[0], dp)
        add(f"T3 {name} weighted error", e_w, abs(f12.error(1)), 5e-5)
        add(f"T3 {name} weighted U", u_w, ittc_u(f12, vals), 5e-5)
        add(
            f"T3 {name} rules order reported",
            "none reported",
            "none reported" if r.order is None else r.order,
            0,
        )
        add(f"T3 {name} rules error", e_r, abs(r.error_estimate), 5e-5)
        add(f"T3 {name} rules U", u_r, r.uncertainty, 5e-5)
        add(f"T3 {name} rules safety factor (text: 3)", 3, r.safety_factor, 0)
    # line 226 percentages (denominator = finest-grid value, as 0.1186/2.8074 = 4.23 %)
    r = least_squares_uncertainty(size(KCS_POINTS), KCS_CF)
    add("L226 KCS friction U %", 9.6, 100 * r.uncertainty / r.f[0], 0.05)
    r = least_squares_uncertainty(size(KCS_POINTS), KCS_CT)
    add("L226 KCS total U %", 16.3, 100 * r.uncertainty / r.f[0], 0.05)
    # Table 4
    for label, ud, un, uv in [
        ("T4 Tab3 2.5/1.7", 2.5, 1.7, 3.0),
        ("T4 Tab3 2.5/0.4", 2.5, 0.4, 2.5),
        ("T4 Tab4 2.5/3.7", 2.5, 3.7, 4.5),
        ("T4 Tab4 2.5/1.5", 2.5, 1.5, 2.9),
        ("T4 Tab6 3.7/2.6", 3.7, 2.6, 4.5),
        ("T4 Tab6 3.7/1.0", 3.7, 1.0, 3.8),
        ("T4 Tab7 3.7/3.6", 3.7, 3.6, 5.2),
        ("T4 Tab7 3.7/1.4", 3.7, 1.4, 4.0),
    ]:
        E = {
            "T4 Tab3 2.5/1.7": 7.2,
            "T4 Tab3 2.5/0.4": 8.5,
            "T4 Tab4 2.5/3.7": 5.9,
            "T4 Tab4 2.5/1.5": 8.1,
            "T4 Tab6 3.7/2.6": 5.2,
            "T4 Tab6 3.7/1.0": 5.5,
            "T4 Tab7 3.7/3.6": 5.5,
            "T4 Tab7 3.7/1.4": 6.6,
        }[label]
        st = validation_statement(100 - E, 100, u_data=ud, u_input=0, u_numerical=un)
        add(label + " U_V %", uv, st.uncertainty, 0.05)
        add(label + " validated", False, st.validated, 0)
    obs = [
        96.90,
        98.18,
        98.25,
        98.61,
        99.03,
        99.49,
        99.56,
        99.74,
        99.89,
        100.07,
        100.33,
        100.42,
        100.68,
        100.95,
        101.11,
        101.20,
        101.57,
        101.84,
        102.36,
        102.72,
    ]
    rr = repeat_run_uncertainty(obs)
    add("T4 GUM s", 1.489, rr.standard_deviation, 5e-4)
    add("T4 GUM s/sqrt20", 0.333, rr.standard_deviation / math.sqrt(20), 5e-4)
    # Table 5
    rec = json.loads(Path("docs/api/cfd/sloshing-convergence.json").read_text(encoding="utf-8"))
    sw = rec["mesh_sweep"]
    r = least_squares_uncertainty(
        [1 / s["cells_per_breadth"] for s in sw], [s["freq_meas_hz"] for s in sw]
    )
    add("T5 finest f Hz", 0.755807, r.f[0], 5e-7)
    add("T5 order", 0.16, r.order, 0.005)
    add(
        "T5 model",
        "h + h2, without weights",
        "h + h2, without weights"
        if (r.fit.model, r.fit.weighted) == ("12", False)
        else f"{r.fit.model} w={r.fit.weighted}",
        0,
    )
    add("T5 safety factor", 3, r.safety_factor, 0)
    add("T5 U Hz", 0.00040, r.uncertainty, 5e-6)
    add("T5 U %", 0.053, 100 * r.uncertainty / r.f[0], 5e-4)
    gap = r.f[0] - rec["analytical_freq_hz"]
    add("T5 gap Hz", -0.00225, gap, 5e-6)
    add("T5 gap %", -0.30, 100 * gap / rec["analytical_freq_hz"], 0.005)
    add("T5 gap / U", 5.6, abs(gap) / r.uncertainty, 0.05)
    return out
