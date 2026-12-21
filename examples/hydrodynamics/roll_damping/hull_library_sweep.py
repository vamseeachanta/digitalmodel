"""Roll damping across a generic prismatic hull library, with and without bilge keels.

Runs :mod:`digitalmodel.hydrodynamics.roll_damping_hull_library` over:

* ``library``: box, 45 deg chamfer and rounded bilge (corner 5 % of beam),
  bare and with bilge keels (1.5 % of beam deep, half the length), at 3, 5,
  10 and 15 deg, each at its strip-theory natural period;
* ``beam_draft``: B/T 3 to 10 with G at the waterline, box, chamfer and
  rounded, at 5 and 10 deg;
* ``corner``: corner size 0 to 10 % of beam, rounded and chamfer, at 5 deg;
* ``keel``: keel depth 0 to 3 % of beam on the rounded hull, at 5 and 10 deg;
* ``period``: forced roll of the box and the rounded hull with keels at
  periods 6 to 14 s, 5 deg;
* ``amplitude``: 1 to 15 deg for box, rounded and rounded with keels;
* ``benchmarks``: public decay tests (Kim, Kim and Ha 2015 box model with
  three keel lengths; Journee and Massie 2001 eq. 7.174 barge fit);
* ``section_flow``: rigid-body hull velocity and potential-flow slip velocity
  round the box, chamfer and rounded sections at the natural frequency;
* ``benchmarks_2d``: two further public 2-D data sets (r3): the sharp B/T 6
  barge section free decay of Jung, Suh and Chun (2007), also repeated by 2-D
  CFD in Gu, Day and Boulougouris (2015), and the forced roll of a rounded
  section with bilge keels of Yildiz et al. (2019), as B44_hat;
* ``explorer``: :func:`roll_damping_hull_library.explorer_constants` on a grid
  of B/T 3 to 10 and bilge radius 0 to 10 % of beam (KG 7 m), the inputs of
  the interactive charts, which evaluate eddy making, keels and friction live
  with the same equations.

Usage::

    python examples/hydrodynamics/roll_damping/hull_library_sweep.py --out sweep.json

All hulls are generic (L 100 m, B 30 m, T 5 m, KG 7 m unless stated).
"""

from __future__ import annotations

import argparse
import json
import math
from dataclasses import replace

import numpy as np

from digitalmodel.hydrodynamics import roll_damping_hull_library as lib

PANELS = 100


def _rows(hulls, amps, periods=None):
    return lib.sweep(hulls, amps, periods, panels=PANELS)


def library():
    return _rows(lib.standard_library(), [3, 5, 10, 15])


def beam_draft():
    hulls = []
    for shape, corner in (("box", 0.0), ("chamfer", 0.05), ("rounded", 0.05)):
        base = lib.HullForm(shape, shape, 100.0, 30.0, 5.0, 5.0, corner=corner * 30.0)
        for h in lib.hull_family(base, beam_draft=[3, 4, 5, 6, 8, 10], corner_beam=[corner], kg_draft=[1.0]):
            if shape == "chamfer" and h.shape != "box":
                h = replace(h, shape="chamfer")
            hulls.append(replace(h, name=f"{shape} B/T{30.0 / h.draft:g}"))
    return _rows(hulls, [5, 10])


def corner():
    hulls = [lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0)]
    for shape in ("rounded", "chamfer"):
        for c in (0.01, 0.02, 0.05, 0.1):
            hulls.append(lib.HullForm(f"{shape} c/B{c:g}", shape, 100.0, 30.0, 5.0, 7.0, corner=c * 30.0))
    return _rows(hulls, [5])


def keel():
    hulls = []
    for k in (0.0, 0.005, 0.01, 0.015, 0.02, 0.03):
        hulls.append(
            lib.HullForm(
                f"rounded k/B{k:g}", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5,
                keel_breadth=k * 30.0, keel_length_fraction=0.5 if k else 0.0,
            )
        )
    return _rows(hulls, [5, 10])


def period():
    hulls = [
        lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0),
        lib.HullForm("rounded+keels", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5, keel_breadth=0.45, keel_length_fraction=0.5),
    ]
    return _rows(hulls, [5], [6, 7, 8, 9, 10, 11, 12, 14])


def amplitude():
    hulls = [h for h in lib.standard_library() if h.name in ("box", "rounded", "rounded+keels")]
    return _rows(hulls, [1, 2, 3, 5, 7.5, 10, 12.5, 15])


def benchmarks():
    out = []
    # Kim, Kim and Ha (2015): L 1.00 m, B 0.25 m, T 0.08 m, KG 0.077 m,
    # R 0.025 m, damped period about 1.20 s, keels 25/50/100 % of length,
    # protrusion read as 9.5 mm (text extraction; table not read). Fresh water.
    base = lib.HullForm("kim2015", "rounded", 1.0, 0.25, 0.08, 0.077, corner=0.025)
    lo, hi = 0.05, 0.6
    for _ in range(40):
        mid = 0.5 * (lo + hi)
        r = lib.evaluate(replace(base, kxx_ratio=mid), math.radians(5), rho=1000.0, nu=1.14e-6, panels=80)
        lo, hi = (mid, hi) if r.natural_period < 1.20 else (lo, mid)
    kxx = 0.5 * (lo + hi)
    measured = {
        "K0": (0.0, 0.0, (1.0, 1.2, 1.3)),
        "K1": (0.0095, 0.25, (2.6, 3.8, 5.0)),
        "K2": (0.0095, 0.5, (4.1, 6.5, 8.9)),
        "K3": (0.0095, 1.0, (6.8, 10.8, 15.0)),
    }
    for key, (b, frac, zetas) in measured.items():
        h = replace(base, name=f"kim2015-{key}", kxx_ratio=kxx, keel_breadth=b, keel_length_fraction=frac)
        for amp, zm in zip((5, 10, 15), zetas):
            row = lib.evaluate(h, math.radians(amp), rho=1000.0, nu=1.14e-6, panels=80).as_row()
            row.update(case=key, measured_pct=zm, kxx_fitted=kxx, source="kim2015")
            out.append(row)
    for bt in (4, 6, 8):
        d = 30.0 / bt
        h = lib.HullForm(f"journee B/T{bt}", "box", 100.0, 30.0, d, d)
        for amp in (5, 10, 15):
            row = lib.evaluate(h, math.radians(amp), panels=PANELS).as_row()
            row.update(case=f"B/T{bt}", measured_pct=100 * (0.0013 * bt**2 + 0.5 * math.radians(amp)), source="journee-massie2001")
            out.append(row)
    return out


def section_flow():
    out = {}
    for h in (
        lib.HullForm("box", "box", 100.0, 30.0, 5.0, 7.0),
        lib.HullForm("chamfer", "chamfer", 100.0, 30.0, 5.0, 7.0, corner=1.5),
        lib.HullForm("rounded", "rounded", 100.0, 30.0, 5.0, 7.0, corner=1.5),
    ):
        res = lib.evaluate(h, math.radians(5), panels=PANELS)
        pts = lib.section_contour(h, 240)
        rad = lib.solve_section_radiation(pts, res.omega, (0.0, h.kg - h.draft))
        rigid = lib.roll_velocity_on_contour(pts, (0.0, h.kg - h.draft), res.omega, math.radians(5))
        slip = np.abs(rad.slip_velocity("roll")) * res.omega * math.radians(5)
        out[h.name] = {
            "omega": res.omega,
            "x": rigid["x"].tolist(),
            "y": rigid["y"].tolist(),
            "speed": rigid["speed"].tolist(),
            "tangential": rigid["tangential"].tolist(),
            "normal": rigid["normal"].tolist(),
            "slip": slip.tolist(),
        }
    return out


def _fit_kxx(base, period, amp_deg, **kw):
    lo, hi = 0.05, 0.8
    for _ in range(40):
        mid = 0.5 * (lo + hi)
        r = lib.evaluate(replace(base, kxx_ratio=mid), math.radians(amp_deg), **kw)
        lo, hi = (mid, hi) if r.natural_period < period else (lo, mid)
    return 0.5 * (lo + hi)


def benchmarks_2d():
    out = []
    fresh = dict(rho=1000.0, nu=1.0e-6, panels=80)
    # Jung, Suh and Chun (2007): L 0.9 m, B 0.3 m, d 0.05 m, sharp corners, no
    # keel, roll axis at the waterline (hinged at G), measured natural period
    # 0.93 s, released from 15 deg; reported damping ratio 0.106 (pp. 269-271).
    # Gu, Day and Boulougouris (2015) 2-D CFD of the same section: 0.103.
    base = lib.HullForm("jung2007", "box", 0.9, 0.3, 0.05, 0.05)
    kxx = _fit_kxx(base, 0.93, 10.0, **fresh)
    for amp in (5.0, 10.0, 15.0):
        row = lib.evaluate(replace(base, kxx_ratio=kxx), math.radians(amp), **fresh).as_row()
        row.update(case="B/T6 sharp", measured_pct=10.6, cfd_pct=10.3, kxx_fitted=kxx, source="jung2007")
        out.append(row)
    # Yildiz, Sener, Yurtseven and Katayama (2019): 2-D midship section L 0.8 m,
    # B 0.237 m, d 0.042 m, bilge radius 0.035 m, keel 0.010 m over the whole
    # length, KG 0.072 m, forced roll at T 1.2 s. CFD B44_hat read from their
    # Fig. 9 (+/- 0.001); B44_hat = B44 / (rho V B**2) sqrt(B / 2g).
    h = lib.HullForm("yildiz2019", "rounded", 0.8, 0.237, 0.042, 0.072, corner=0.035,
                     keel_breadth=0.010, keel_length_fraction=1.0)
    cfd = {8.59: 0.025, 11.38: 0.034, 14.38: 0.039, 20.0: 0.044, 27.27: 0.040}
    w = 2.0 * math.pi / 1.2
    scale = 1000.0 * h.section_area * h.length * h.beam**2 / math.sqrt(h.beam / (2.0 * lib.STANDARD_GRAVITY))
    for amp, b_cfd in cfd.items():
        try:
            r = lib.evaluate(h, math.radians(amp), w, **fresh)
        except lib.rdc.RollDampingComponentError as exc:
            out.append(dict(name=h.name, amplitude_deg=amp, error=str(exc), source="yildiz2019"))
            continue
        row = r.as_row()
        row.update(case="rounded + keels, forced", b44_hat=r.total / scale, b44_hat_viscous=r.viscous / scale,
                   b44_hat_keel=r.bilge_keel / scale, b44_hat_eddy=r.eddy / scale, b44_hat_wave=r.wave / scale,
                   b44_hat_cfd=b_cfd, source="yildiz2019")
        out.append(row)
    return out


EXPLORER_BT = (3, 4, 5, 6, 7, 8, 10)
EXPLORER_RB = (0.0, 0.01, 0.02, 0.03, 0.05, 0.075, 0.1)


def explorer():
    out = []
    for bt in EXPLORER_BT:
        for rb in EXPLORER_RB:
            draft = 30.0 / bt
            corner = rb * 30.0
            if corner >= 0.9 * draft:
                continue  # bilge arcs would meet the waterline: not a barge form
            shape = "rounded" if rb > 0 else "box"
            h = lib.HullForm(f"{shape} B/T{bt:g} r/B{rb:g}", shape, 100.0, 30.0, draft, 7.0, corner=corner)
            row = lib.explorer_constants(h, panels=PANELS)
            row.update(beam_draft=bt, corner_beam=rb)
            out.append(row)
    return out


def main(argv=None):
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--out", required=True)
    args = parser.parse_args(argv)
    result = {
        "library": library(),
        "beam_draft": beam_draft(),
        "corner": corner(),
        "keel": keel(),
        "period": period(),
        "amplitude": amplitude(),
        "benchmarks": benchmarks(),
        "section_flow": section_flow(),
        "benchmarks_2d": benchmarks_2d(),
        "explorer": explorer(),
    }
    with open(args.out, "w", encoding="utf-8") as fh:
        json.dump(result, fh, indent=1, default=float)
    print(f"wrote {args.out}")


if __name__ == "__main__":
    main()
