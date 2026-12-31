"""HT-05 closed-form checks on the channel pressure drop, before any CFD result is read.

1. Shah and London (1978): f Re polynomial and K(inf) for a rectangular duct, as in
   ``ht05_cold_plate.friction``, checked against the exact series for f Re.
2. The same fully developed flow solved with the finite-volume stencil the solver uses
   (cell-centred, wall gradient taken over half a cell) on each grid's cells across
   the channel. The ratio of its flow to the exact flow at the same pressure gradient
   is the pressure-drop error that the grid alone gives in the developed length.
3. When results.json exists: each grid's computed pressure drop split into that developed part
   and the rest, which is the entrance increment the grid resolves (Shah and London: K(inf) term).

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


def fv_ratio(width: float, height: float, nw: int, nh: int) -> float:
    dx, dy = width / nw, height / nh
    n = nw * nh
    idx = np.arange(n).reshape(nh, nw)
    a = np.zeros((n, n))
    b = np.ones(n)
    for j in range(nh):
        for i in range(nw):
            k = idx[j, i]
            for di, dj, d in ((1, 0, dx), (-1, 0, dx), (0, 1, dy), (0, -1, dy)):
                face = dy if di else dx
                ii, jj = i + di, j + dj
                if 0 <= ii < nw and 0 <= jj < nh:
                    a[k, k] += face / d
                    a[k, idx[jj, ii]] -= face / d
                else:
                    a[k, k] += face / (d / 2)
            b[k] = dx * dy
    u = np.linalg.solve(a, b)
    mean_fv = u.sum() * dx * dy / (width * height)
    return mean_fv / exact_mean(width, height)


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
           "dp_with_entrance_pa": ref["dp_with_entrance_pa"], "grids": {}}
    for name, n in cfg["grids"].items():
        ratio = fv_ratio(g["channel_width"], g["fin_height"], n["channel"], n["height"])
        dp = ref["dp_developed_pa"] / ratio + ref["k_inf"] * head
        out["grids"][name] = {"cells_across": n["channel"], "cells_up": n["height"],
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
    print(json.dumps(out, indent=1))


if __name__ == "__main__":
    main()
