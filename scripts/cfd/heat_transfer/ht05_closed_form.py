"""HT-05 closed-form checks on the channel pressure drop, before any CFD result is read.

1. Shah and London (1978): f Re polynomial and K(inf) for a rectangular duct, as in
   ``ht05_cold_plate.friction``, checked against the exact series for f Re.
2. The same fully developed flow solved with the finite-volume stencil the solver uses
   (cell-centred, wall gradient taken over half a cell) on each grid's cells across
   the channel. The ratio of its flow to the exact flow at the same pressure gradient
   is the pressure-drop error that the grid alone gives in the developed length.
3. The developed Nusselt number (H1) on the same cells, against Shah and London's fit.
4. When results.json exists: each grid's computed pressure drop split into that developed part
   and the rest, which is the entrance increment the grid resolves (Shah and London: K(inf) term);
   and the wetted-wall-to-inlet resistance scaled by that grid's Nusselt error (an estimate).

usage: ht05_closed_form.py   (prints JSON)
"""

from __future__ import annotations

import json
import math

import numpy as np

import ht05_cold_plate as h


def series_f_re(alpha: float, terms: int = 200) -> float:
    """Exact f Re (Fanning) of laminar flow in a rectangle, aspect ratio alpha <= 1 (Shah and London eq. 341)."""
    s = sum(math.tanh((2 * n + 1) * math.pi / (2 * alpha)) / (2 * n + 1) ** 5 for n in range(terms))
    return 24 / ((1 + alpha) ** 2 * (1 - 192 * alpha / math.pi**5 * s))


def fv_matrix(width: float, height: float, nw: int, nh: int) -> tuple[np.ndarray, float]:
    """Cell-centred Laplacian on uniform cells, wall value zero taken half a cell away; returns (A, cell area)."""
    dx, dy = width / nw, height / nh
    n = nw * nh
    a = np.zeros((n, n))
    for j in range(nh):
        for i in range(nw):
            k = j * nw + i
            for di, dj, d in ((1, 0, dx), (-1, 0, dx), (0, 1, dy), (0, -1, dy)):
                face = dy if di else dx
                ii, jj = i + di, j + dj
                if 0 <= ii < nw and 0 <= jj < nh:
                    a[k, k] += face / d
                    a[k, jj * nw + ii] -= face / d
                else:
                    a[k, k] += face / (d / 2)
    return a, dx * dy


def nu_h1_polynomial(alpha: float) -> float:
    """Shah and London Nusselt number, rectangular duct, H1 condition, four walls heated."""
    return 8.235 * (1 - 2.0421 * alpha + 3.0853 * alpha**2 - 2.4765 * alpha**3 + 1.0578 * alpha**4
                    - 0.1861 * alpha**5)


def fv_nu_h1(width: float, height: float, nw: int, nh: int) -> float:
    """Developed Nusselt number (H1: uniform axial flux, uniform wall temperature round the duct) on the FV grid."""
    a, area = fv_matrix(width, height, nw, nh)
    u = np.linalg.solve(a, np.full(nw * nh, area))
    theta = np.linalg.solve(a, area * u / u.mean())
    bulk = (u * theta).sum() / u.sum()
    dh = 2 * width * height / (width + height)
    return width * height / (2 * (width + height)) * dh / bulk


def fv_ratio(width: float, height: float, nw: int, nh: int) -> float:
    """Mean velocity of -lap(u) = 1 on the FV grid over the exact mean (>1: pressure drop under-predicted)."""
    a, area = fv_matrix(width, height, nw, nh)
    u = np.linalg.solve(a, np.full(nw * nh, area))
    return u.mean() / exact_mean(width, height)


def exact_mean(width: float, height: float, terms: int = 200) -> float:
    """Exact mean velocity of -lap(u) = 1 on a width x height rectangle (series)."""
    a, b = min(width, height) / 2, max(width, height) / 2
    s = sum(math.tanh((2 * n + 1) * math.pi * b / (2 * a)) / (2 * n + 1) ** 5 for n in range(terms))
    return a**2 / 3 * (1 - 192 * a / (math.pi**5 * b) * s)


def main() -> None:
    cfg = h.load()
    g = cfg["geometry_mm"]
    ref = h.friction(cfg)
    alpha = g["channel_width"] / g["fin_height"]
    exact = series_f_re(alpha)
    head = 0.5 * cfg["water"]["rho"] * ref["velocity_m_s"] ** 2
    out = {"aspect_ratio": alpha, "reynolds": ref["reynolds"],
           "l_plus": g["length"] * h.MM / (ref["dh_m"] * ref["reynolds"]),
           "f_re_polynomial": ref["f_re"], "f_re_series": exact,
           "f_re_polynomial_error_pct": 100 * (ref["f_re"] / exact - 1),
           "dp_developed_pa": ref["dp_developed_pa"], "dp_entrance_increment_pa": ref["k_inf"] * head,
           "dp_with_entrance_pa": ref["dp_with_entrance_pa"],
           "nu_h1_polynomial": nu_h1_polynomial(alpha),
           "nu_h1_fv_24x120": fv_nu_h1(g["channel_width"], g["fin_height"], 24, 120), "grids": {}}
    for name, n in cfg["grids"].items():
        ratio = fv_ratio(g["channel_width"], g["fin_height"], n["channel"], n["height"])
        dp = ref["dp_developed_pa"] / ratio + ref["k_inf"] * head
        nu = fv_nu_h1(g["channel_width"], g["fin_height"], n["channel"], n["height"])
        out["grids"][name] = {"cells_across": n["channel"], "cells_up": n["height"],
                              "nu_h1_fv": nu, "nu_h1_error_pct": 100 * (nu / out["nu_h1_polynomial"] - 1),
                              "fv_flow_over_exact": ratio, "developed_dp_error_pct": 100 * (1 / ratio - 1),
                              "expected_dp_pa": dp,
                              "expected_error_against_shah_london_pct": 100 * (dp / ref["dp_with_entrance_pa"] - 1)}
    record = h.DOC / "results.json"
    if record.is_file():  # split each computed pressure drop into developed flow on its grid and entrance
        for name, run in json.loads(record.read_text(encoding="utf-8"))["grids"].items():
            developed = ref["dp_developed_pa"] / out["grids"][name]["fv_flow_over_exact"]
            entrance = run["pressure_drop_pa"] - developed
            out["grids"][name] |= {"cfd_dp_pa": run["pressure_drop_pa"], "developed_on_this_grid_pa": developed,
                                   "entrance_part_pa": entrance,
                                   "entrance_part_over_k_inf_term": entrance / (ref["k_inf"] * head)}
            # convective part scaled by the grid's Nusselt error (an estimate: the plate is heated on three
            # walls through fins, the closed form on four); then the total with that part corrected
            wet = run["resistance_parts_k_w"]["wetted_wall_to_inlet"]
            fixed = wet * (1 + out["grids"][name]["nu_h1_error_pct"] / 100)
            out["grids"][name] |= {"r_wetted_to_inlet_k_w": wet, "r_wetted_to_inlet_corrected_k_w": fixed,
                                   "r_total_k_w": run["r_junction_to_inlet_k_w"],
                                   "r_total_corrected_k_w": run["r_junction_to_inlet_k_w"] + fixed - wet}
    print(json.dumps(out, indent=1))


if __name__ == "__main__":
    main()
