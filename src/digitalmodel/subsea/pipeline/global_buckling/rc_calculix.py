"""CalculiX cross-check of the residual-curvature (RC) buckling model (#5841).

Writes a CalculiX 2.21 deck for a case of :func:`solve_rc_buckling` and
screens the displacements CalculiX returns, so the free route the issue names
can be compared with the Python solver.

Representation, each part checked against closed form with ccx 2.21:

* B32R pipe beams, planar (z and rotations about x and y held).
* Poisson's ratio 0 in the beam.  CalculiX expands B32R into solids; with
  nu = 0.3 a simply supported 100 m beam under 1 kN deflects 0.5223 m against
  PL^3/(48 EI) = 0.6026 m (0.6027 m with nu = 0).  The pressure term
  dp_i A_i (1 - 2 nu) / (E A) keeps the pipe's nu in the equivalent temperature.
* RC curvature 1/R over [a, b] as the end moments -/+ EI/R at a and b, each a
  lateral force couple EI/(R h) on the mid-side nodes h apart. The resultant
  moment is exact, but the bending response is a mesh-dependent approximation
  even for an elastic section. The couple keeps its global direction. A thermal
  gradient gives the right free curvature but 1.44 times the response on
  springs.  On 16 kN/m2 springs the couple is within 0.4 % of a
  finite-difference solution, and a point load within 0.05 % of Hetenyi.
* Friction: nonlinear elastic SPRINGA springs (k = mu W h / mobilisation,
  capped at mu W h, 0.1 % hardening) to fixed ground nodes, not the solver's
  elastic-plastic slip.
* Lay, pressure and temperature are implicit dynamic steps of ``period_s``
  with lateral dashpots stabilisation k_lat period_s / 60, then a dynamic hold
  of three periods.  ccx 2.21 stops (gen3dforc, singular system) when a static
  step carrying a point load is followed by a dynamic step.

Benchmark (mu_l 1.0, mu_a 0.6, dT 120 K, elastic section, index strain /
(f_y/E)): RC 20 m, ccx 0.945 at x = 500 m (crown) against the solver's 0.969
(crown); RC 40 m, ccx 0.673 at x = 462.5 m against 0.730 at x = 462 m (side
lobe).  The solver's 40 m index is 0.715 to 0.730 as its stabilisation or
step count changes.  One case takes 540 to 580 s on 4 threads.
"""
from __future__ import annotations

import math
import re

import numpy as np

from digitalmodel.common.validate import finite_values, positive

from .residual_curvature import OperatingLoads, RCLayout, RCPipe, Seabed, _eps0

_BLOCK = re.compile(r"displacements \(vx,vy,vz\) for set NALL and time\s+\S+")


def _case_input(name, value, cls):
    if value is None:
        return cls()
    if not isinstance(value, cls):
        raise ValueError(f"{name} must be a {cls.__name__} or None")
    return value


def _grid(value: float, h: float, what: str) -> int:
    k = round(value / h)
    if not math.isclose(k * h, value, rel_tol=1e-9, abs_tol=1e-9 * h):
        raise ValueError(f"{what} ({value!r} m) must be a whole number of elements of {h!r} m")
    return int(k)


def _layout_grid(layout: RCLayout, h: float) -> tuple[int, int, int]:
    """(elements, RC start node, RC end node) on the h grid, or ValueError."""
    centres = layout.rc_centres_m()
    if layout.end_condition != "fixed" or len(centres) != 1:
        raise ValueError("the deck models fixed ends and one RC section")
    n = _grid(layout.route_length_m, h, "route length")
    ia = _grid(centres[0] - layout.rc_length_m / 2, h, "RC start")
    ib = _grid(centres[0] + layout.rc_length_m / 2, h, "RC end")
    if ib - ia < 2:
        raise ValueError("the RC section must span at least two elements")
    if ia < 1 or ib >= n:
        raise ValueError("the force couples need one element outside each RC end")
    return n, ia, ib


def calculix_deck(pipe: RCPipe | None = None, seabed: Seabed | None = None,
                  layout: RCLayout | None = None, loads: OperatingLoads | None = None,
                  *, element_length_m: float = 1.0, period_s: float = 100.0,
                  stabilisation: float = 0.05, lay_only: bool = False) -> str:
    """CalculiX input deck for one RC section on a route with fixed ends [SI].

    Accepted domain: positive finite ``element_length_m``, ``period_s`` and
    ``stabilisation``; fixed ends and one RC section of at least two elements
    with a full element beyond each end. All ends lie on the grid (floats within
    rel 1e-9 count as on it); friction mobilisation below 1000 m.  ``lay_only`` stops after the lay step.
    """
    pipe = _case_input("pipe", pipe, RCPipe)
    seabed = _case_input("seabed", seabed, Seabed)
    layout = _case_input("layout", layout, RCLayout)
    loads = _case_input("loads", loads, OperatingLoads)
    h = positive("element_length_m", element_length_m)
    period = positive("period_s", period_s)
    stab = positive("stabilisation", stabilisation)
    if not isinstance(lay_only, bool):
        raise TypeError(f"lay_only must be a bool, got {lay_only!r}")
    if max(seabed.lateral_mobilisation_m, seabed.axial_mobilisation_m) >= 1e3:
        raise ValueError("friction mobilisation must be below 1000 m")
    n, ia, ib = _layout_grid(layout, h)
    a = pipe.expansion_per_K
    w = pipe.submerged_weight_N_m * h
    fl, fa = seabed.lateral_friction * w, seabed.axial_friction * w
    couple = pipe.ei_Nm2 / layout.rc_radius_m / h
    ng = 2 * n + 1  # pipe nodes 1..ng at h/2; ground nodes follow
    out = ["*NODE,NSET=NALL"] + [f"{i + 1},{i * h / 2:.9g},0,0" for i in range(ng)]
    out += ["*NODE,NSET=GRD"] + [f"{ng + i},{i * h:.9g},-1e4,0" for i in range(1, n)]
    out += [f"{ng + n + i},{i * h - 1e4:.9g},0,0" for i in range(1, n)]
    out += ["*ELEMENT,TYPE=B32R,ELSET=PIPE"]
    out += [f"{i + 1},{2 * i + 1},{2 * i + 2},{2 * i + 3}" for i in range(n)]
    for k, name in enumerate(("SLAT", "SAX", "DLAT")):
        typ = "DASHPOTA" if name == "DLAT" else "SPRINGA"
        g0 = ng + (n if name == "SAX" else 0)
        out += [f"*ELEMENT,TYPE={typ},ELSET={name}"]
        out += [f"{(k + 1) * n + i},{2 * i + 1},{g0 + i}" for i in range(1, n)]
    for name, f, mob in (("SLAT", fl, seabed.lateral_mobilisation_m),
                         ("SAX", fa, seabed.axial_mobilisation_m)):
        top = f * (1.0 + 1e-3 * (1e3 - mob) / mob)
        out += [f"*SPRING,ELSET={name},NONLINEAR"] + [
            f"{F:.9e},{d:.9e}" for F, d in
            ((-top, -1e3), (-f, -mob), (0.0, 0.0), (f, mob), (top, 1e3))]
    damp = stab * fl / seabed.lateral_mobilisation_m * period / 60.0
    out += ["*DASHPOT,ELSET=DLAT", "", f"{damp:.9e}", "*MATERIAL,NAME=STEEL",
            "*ELASTIC", f"{pipe.e_modulus_pa:.9e},0.", "*EXPANSION", f"{a:.9e}",
            "*DENSITY", "7850.", "*BEAM SECTION,ELSET=PIPE,MATERIAL=STEEL,SECTION=PIPE",
            f"{pipe.od_m / 2:.9g},{pipe.wt_m:.9g}", "0,0,1", "*BOUNDARY", "1,1,3",
            f"{ng},1,3", "NALL,3,5", "GRD,1,3",
            "*INITIAL CONDITIONS,TYPE=TEMPERATURE", "NALL,0.", "GRD,0."]
    temps = [_eps0(pipe, loads, p, t, 1.0, "fixed") / a for p, t in ((0, 0), (1, 0), (1, 1))]
    pts = ",".join(f"{(k + 1) * period:.9g},{v:.9e}" for k, v in enumerate(temps))
    out += ["*AMPLITUDE,NAME=AT,TIME=TOTAL TIME", f"0.,0.,{pts},1.e9,{temps[-1]:.9e}",
            "*AMPLITUDE,NAME=AM,TIME=TOTAL TIME", f"0.,0.,{period:.9g},1.,1.e9,1."]
    incs = ((4, 4), (4, 4), (50, 50), (10, 2))  # period / (initial, maximum)
    for k, (i0, i1) in enumerate(incs[:1] if lay_only else incs):
        span = 3 * period if k == 3 else period
        out += ["*STEP,NLGEOM,INC=10000", "*DYNAMIC",
                f"{period / i0:.9g},{span:.9g},{period * 1e-8:.9g},{period / i1:.9g}"]
        if k == 0:
            na, nb = 2 * ia + 1, 2 * ib + 1
            out += ["*TEMPERATURE,AMPLITUDE=AT", "NALL,1.", "GRD,0.", "*CLOAD,AMPLITUDE=AM",
                    f"{na - 1},2,{couple:.9e}", f"{na + 1},2,{-couple:.9e}",
                    f"{nb - 1},2,{-couple:.9e}", f"{nb + 1},2,{couple:.9e}"]
        out += ["*NODE PRINT,NSET=NALL", "U", "*END STEP"]
    return "\n".join(out) + "\n"


def last_displacements(dat_text: str) -> np.ndarray:
    """(nodes, 3) displacements of the last NALL block of a CalculiX .dat file."""
    blocks = _BLOCK.split(dat_text)
    if len(blocks) < 2:
        raise ValueError("no NALL displacement block in the .dat text")
    block = re.split(r"(?m)^.* for set \S+ and time\b", blocks[-1], maxsplit=1)[0]
    rows = [line.split() for line in block.splitlines() if line.strip()]
    if not rows:
        raise ValueError("empty NALL displacement block")
    try:
        values = []
        for node, row in enumerate(rows, start=1):
            if len(row) != 4 or int(row[0]) != node:
                raise ValueError(f"expected node {node} and three components")
            values.append([float(v) for v in row[1:]])
    except ValueError as exc:
        raise ValueError(f"malformed displacement row: {exc}") from None
    return finite_values("displacements", np.array(values, dtype=float))


def screen_displacements(u: np.ndarray, pipe: RCPipe | None = None,
                         layout: RCLayout | None = None, loads: OperatingLoads | None = None,
                         *, element_length_m: float = 1.0) -> dict:
    """Peak index strain / (f_y / E), its x and max lateral of a final state.

    ``u`` is :func:`last_displacements` of the full deck with the same inputs:
    2 n + 1 rows of finite values at h/2 spacing; the layout domain is the deck's.  Strain is the solver's
    ``|kappa - kappa_0| r_o - N / EA`` with N = S_eff + p_i A_i - p_e A_o.
    """
    pipe = _case_input("pipe", pipe, RCPipe)
    layout = _case_input("layout", layout, RCLayout)
    loads = _case_input("loads", loads, OperatingLoads)
    h = positive("element_length_m", element_length_m)
    u = finite_values("u", u)
    n = _layout_grid(layout, h)[0]
    if u.ndim != 2 or u.shape != (2 * n + 1, 3):
        raise ValueError(f"u must have shape ({2 * n + 1}, 3), got {u.shape}")
    xs = np.arange(2 * n + 1) * h / 2
    x, y = xs + u[:, 0], u[:, 1]
    ds = np.hypot(np.diff(x), np.diff(y))
    if np.any(ds == 0):
        raise ValueError("u collapses a pipe segment to zero length")
    ang = np.unwrap(np.arctan2(np.diff(y), np.diff(x)))
    kap = np.empty_like(xs)
    kap[1:-1] = np.diff(ang) / (0.5 * (ds[1:] + ds[:-1]))
    kap[0], kap[-1] = kap[1], kap[-2]
    c, half = layout.rc_centres_m()[0], layout.rc_length_m / 2
    inside = np.abs(xs - c) < half * (1 - 1e-9)
    k0 = np.where(inside, 1.0 / layout.rc_radius_m, 0.0)
    seg = pipe.ea_N * (ds / (h / 2) - 1.0 - _eps0(pipe, loads, 1, 1, 1, "fixed"))
    s_eff = np.concatenate(([seg[0]], 0.5 * (seg[1:] + seg[:-1]), [seg[-1]]))
    n_wall = (s_eff + loads.internal_pressure_at(1.0) * pipe.internal_area_m2
              - loads.external_pressure_pa * math.pi / 4 * pipe.od_m**2)
    strain = np.maximum(0.0, np.abs(kap - k0) * pipe.od_m / 2 - n_wall / pipe.ea_N)
    index = strain * pipe.e_modulus_pa / pipe.smys_pa
    i = int(np.argmax(index))
    return {"peak_index": float(index[i]), "peak_x_m": float(xs[i]),
            "max_lateral_m": float(np.max(np.abs(y)))}
