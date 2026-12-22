"""Padeye FEA for the code-spread report: APDL deck, result reader, linearisation, sketch.

The model is the padeye of the ``lifting_padeye`` code checks (DNVGL-ST-N001 P.2.7/P.2.8 and
DNV 2.7-3 A.3/A.4): a round-head plate of outer radius R about the pin hole, straight sides
down to a fixed base, no cheek plates, loaded in plane along the plate axis.

* Half model about the load axis (UX = 0 on x = 0), PLANE183 plane stress with thickness,
  linear elastic steel, units N, mm, MPa. The base is fixed ``base_depth_mm`` below the hole
  centre (default 2R); that depth is a modelling choice, not a code input.
* ``load_model="cosine"``: radial pressure p0 cos(phi) on the loaded half of the hole,
  phi from the load axis, p0 = 2F / (pi r t). The problem is linear.
* ``load_model="contact"``: an elastic pin of the code pin diameter, frictionless contact
  (CONTA172/TARGE169, augmented Lagrange) with the hole clearance of the code inputs.
  Contact makes the solve non-linear in the load; the material stays linear.

``apdl_deck`` writes the deck; ``read_run`` reads the CSV files the deck writes; ``metrics``
linearises the stresses on the two sections the codes check (ligament above the hole for
tear-out, net section beside the hole) and reads the bearing values at the hole.
Nothing here needs a licence; running the deck needs MAPDL.
"""
from __future__ import annotations

import csv
import math
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping

import numpy as np

from digitalmodel.solvers.calculix.stress_linearization import equivalent, linearize

LOAD_MODELS = ("cosine", "contact")
NDIV = 100  # path divisions on each classification line
HOLE_DIV = 180  # path divisions round the hole


@dataclass(frozen=True)
class PadeyeFe:
    """One padeye FE run: geometry of the code check, load, element size and load model."""

    plate_thickness_mm: float
    pin_diameter_mm: float
    hole_diameter_mm: float
    outer_radius_mm: float
    load_kn: float  # total in-plane load on the padeye, along its axis
    element_mm: float  # element edge on the hole, pin and both classification lines
    load_model: str = "cosine"
    base_depth_mm: float | None = None  # hole centre to fixed base; default 2R
    youngs_modulus_mpa: float = 210_000.0
    poisson: float = 0.3
    export_mesh: bool = False

    def __post_init__(self) -> None:
        if self.load_model not in LOAD_MODELS:
            raise ValueError(f"load_model must be one of {LOAD_MODELS}")
        for name in ("plate_thickness_mm", "pin_diameter_mm", "hole_diameter_mm", "outer_radius_mm",
                     "load_kn", "element_mm", "youngs_modulus_mpa"):
            value = getattr(self, name)
            if isinstance(value, bool) or not math.isfinite(value) or value <= 0.0:
                raise ValueError(f"{name} must be finite and positive")
        if self.pin_diameter_mm > self.hole_diameter_mm:
            raise ValueError("pin_diameter_mm must not exceed hole_diameter_mm")
        if self.outer_radius_mm <= self.hole_diameter_mm / 2.0:
            raise ValueError("outer_radius_mm must exceed the hole radius")
        if self.base_depth_mm is not None and self.base_depth_mm <= self.hole_diameter_mm / 2.0:
            raise ValueError("base_depth_mm must exceed the hole radius")

    @property
    def depth_mm(self) -> float:
        return self.base_depth_mm if self.base_depth_mm is not None else 2.0 * self.outer_radius_mm

    @property
    def name(self) -> str:
        return f"padeye_{self.load_model}_h{self.element_mm:g}mm_{self.load_kn:.0f}kN".replace(".", "p")


def _f(value: float) -> str:
    return repr(float(value))


def apdl_deck(model: PadeyeFe) -> str:
    """The complete batch MAPDL input for ``model``; it writes summary, path and hole CSV files."""
    m = model
    contact = m.load_model == "contact"
    lines = [
        "/BATCH",
        f"! {m.name}: written by digitalmodel.code_sensitivity.padeye_fea; units N, mm, MPa",
        "! Half model about the load axis; PLANE183 plane stress with thickness; linear elastic.",
        "/NOPR", f"/TITLE,{m.name}", "/PREP7",
        f"T = {_f(m.plate_thickness_mm)}", f"R = {_f(m.outer_radius_mm)}",
        f"RH = {_f(m.hole_diameter_mm / 2.0)}", f"RP = {_f(m.pin_diameter_mm / 2.0)}",
        "YC = RH-RP", f"H = {_f(m.depth_mm)}", f"ES = {_f(m.element_mm)}",
        f"FH = {_f(500.0 * m.load_kn)}", "TOL = 1.0E-3*RH",
        "ET,1,PLANE183,,,3", "R,1,T",
        f"MP,EX,1,{_f(m.youngs_modulus_mpa)}", f"MP,PRXY,1,{_f(m.poisson)}",
        f"MP,EX,2,{_f(m.youngs_modulus_mpa)}", f"MP,PRXY,2,{_f(m.poisson)}",
        "CYL4,0,0,RH,0,R,90", "RECTNG,0,R,-H,0", "CYL4,0,0,0,-90,RH,0", "ASBA,2,3", "AGLUE,ALL",
    ]
    if contact:
        lines += ["CYL4,0,YC,0,-90,RP,0", "CYL4,0,YC,0,0,RP,90",
                  "ASEL,S,LOC,X,0,0.6*RP", "ASEL,R,LOC,Y,YC-0.6*RP,YC+0.6*RP", "AGLUE,ALL",
                  "ASEL,S,LOC,X,0,0.6*RP", "ASEL,R,LOC,Y,YC-0.6*RP,YC+0.6*RP", "AATT,2,1,1",
                  "ASEL,INVE", "AATT,1,1,1", "ALLSEL"]
    else:
        lines += ["ASEL,ALL", "AATT,1,1,1"]
    lines += [
        "! element size: ES on hole, pin and classification lines; 2ES on the outer arc; 4ES elsewhere",
        "ESIZE,4*ES",
        "CSYS,1", "KSEL,S,LOC,X,RH-TOL,RH+TOL", "CSYS,0", "LSLK,S,1", "LESIZE,ALL,ES,,,,1,,,1",
        "KSEL,S,LOC,X,-TOL,TOL", "KSEL,R,LOC,Y,RH-TOL,R+TOL", "LSLK,S,1", "LESIZE,ALL,ES,,,,1,,,1",
        "KSEL,S,LOC,Y,-TOL,TOL", "KSEL,R,LOC,X,RH-TOL,R+TOL", "LSLK,S,1", "LESIZE,ALL,ES,,,,1,,,1",
        "CSYS,1", "KSEL,S,LOC,X,R-TOL,R+TOL", "CSYS,0", "LSLK,S,1", "LESIZE,ALL,2*ES,,,,1,,,1",
    ]
    if contact:
        lines += ["LOCAL,12,1,0,YC", "KSEL,S,LOC,X,RP-TOL,RP+TOL", "CSYS,0", "LSLK,S,1",
                  "LESIZE,ALL,ES,,,,1,,,1"]
    lines += [
        "ALLSEL", "MSHAPE,0,2D", "MSHKEY,0", "AMESH,ALL",
        "NSEL,S,LOC,X,-TOL,TOL", "D,ALL,UX,0",
        "NSEL,S,LOC,Y,-H-TOL,-H+TOL", "D,ALL,UX,0", "D,ALL,UY,0", "ALLSEL",
    ]
    if contact:
        lines += [
            "ET,3,TARGE169", "ET,4,CONTA172", "KEYOPT,4,2,0", "KEYOPT,4,9,0", "KEYOPT,4,12,0", "R,4",
            "! contact on the hole (padeye), target on the pin",
            "TYPE,4", "REAL,4", "MAT,1",
            "CSYS,1", "NSEL,S,LOC,X,RH-TOL,RH+TOL", "CSYS,0", "ESEL,S,TYPE,,1", "ESEL,R,MAT,,1", "ESLN,R,0", "ESURF",
            "ALLSEL", "TYPE,3", "REAL,4", "MAT,2",
            "CSYS,12", "NSEL,S,LOC,X,RP-TOL,RP+TOL", "CSYS,0", "ESEL,S,MAT,,2", "ESLN,R,0", "ESURF",
            "ALLSEL", "NPC = NODE(0,YC,0)",
            "FINISH", "/SOLU", "ANTYPE,STATIC", "NLGEOM,OFF",
            "! step 1 closes the contact with a small pin displacement; step 2 applies the load",
            "D,NPC,UY,1.0E-3", "NSUBST,2,10,2", "SOLVE",
            "DDELE,NPC,UY", "F,NPC,FY,FH", "NSUBST,10,100,5", "SOLVE", "FINISH",
        ]
    else:
        lines += [
            "! cosine bearing pressure p0 cos(phi) on the loaded half: p = p0 y / RH for y >= 0",
            "P0 = 2*(2*FH)/(3.14159265358979*RH*T)",
            "CSYS,1", "NSEL,S,LOC,X,RH-TOL,RH+TOL", "NSEL,R,LOC,Y,-TOL,90+TOL", "CSYS,0",
            "SFGRAD,PRES,0,Y,0,P0/RH", "SF,ALL,PRES,0", "SFGRAD", "ALLSEL",
            "FINISH", "/SOLU", "ANTYPE,STATIC", "SOLVE", "FINISH",
        ]
    lines += [
        "/POST1", "SET,LAST", "ALLSEL",
        "ESEL,S,TYPE,,1", "ESEL,R,MAT,,1", "NSLE,S", "NSEL,R,LOC,Y,-H-TOL,-H+TOL", "FSUM", "*GET,RY,FSUM,0,ITEM,FY",
        "ESEL,S,TYPE,,1", "ESEL,R,MAT,,1", "NSLE,S", "*GET,NNOD,NODE,0,COUNT", "*GET,NELM,ELEM,0,COUNT",
        "NSORT,S,EQV", "*GET,SMAX,SORT,0,MAX", "*GET,NSM,SORT,0,IMAX", "XSM = NX(NSM)", "YSM = NY(NSM)",
        "NSORT,S,1", "*GET,S1MAX,SORT,0,MAX", "NSORT,S,3", "*GET,S3MIN,SORT,0,MIN", "NUSORT",
        "CPMAX = 0", "UPIN = 0",
    ]
    if contact:
        lines += ["UPIN = UY(NPC)", "ESEL,S,TYPE,,4", "NSLE,S", "NSORT,CONT,PRES", "*GET,CPMAX,SORT,0,MAX",
                  "NUSORT"]
    lines += [
        "*CFOPEN,summary,csv",
        "*VWRITE,RY,SMAX,XSM,YSM,S1MAX,S3MIN,NNOD,NELM,CPMAX,UPIN",
        "(10(E18.10,','))", "*CFCLOS",
        "ESEL,S,TYPE,,1", "ESEL,R,MAT,,1", "NSLE,S",
        f"PATH,LIG,2,30,{NDIV}", "PPATH,1,,0,RH,0", "PPATH,2,,0,R,0",
        "PDEF,SX,S,X", "PDEF,SY,S,Y", "PDEF,SXY,S,XY", "PDEF,SEQ,S,EQV", "PAGET,LIGA,TABLE",
        "*CFOPEN,ligament,csv",
        "*VWRITE,LIGA(1,1),LIGA(1,2),LIGA(1,4),LIGA(1,5),LIGA(1,6),LIGA(1,7),LIGA(1,8)",
        "(7(E18.10,','))", "*CFCLOS",
        f"PATH,NET,2,30,{NDIV}", "PPATH,1,,RH,0,0", "PPATH,2,,R,0,0",
        "PDEF,SX,S,X", "PDEF,SY,S,Y", "PDEF,SXY,S,XY", "PDEF,SEQ,S,EQV", "PAGET,NETA,TABLE",
        "*CFOPEN,net,csv",
        "*VWRITE,NETA(1,1),NETA(1,2),NETA(1,4),NETA(1,5),NETA(1,6),NETA(1,7),NETA(1,8)",
        "(7(E18.10,','))", "*CFCLOS",
        "RHP = RH+0.01",
        f"PATH,HOLE,2,30,{HOLE_DIV}", "PPATH,1,,0,-RHP,0,1", "PPATH,2,,0,RHP,0,1",
        "PDEF,SX,S,X", "PDEF,SY,S,Y", "PDEF,SXY,S,XY", "PDEF,SEQ,S,EQV", "PAGET,HOLA,TABLE",
        "*CFOPEN,hole,csv",
        "*VWRITE,HOLA(1,1),HOLA(1,2),HOLA(1,4),HOLA(1,5),HOLA(1,6),HOLA(1,7),HOLA(1,8)",
        "(7(E18.10,','))", "*CFCLOS",
    ]
    if contact:
        lines += [
            "ESEL,S,TYPE,,4", "NSLE,S,CORNER", "*GET,NCN,NODE,0,COUNT", "*DIM,CPA,ARRAY,NCN,3", "ND = 0",
            "*DO,I,1,NCN", "ND = NDNEXT(ND)", "CPA(I,1) = NX(ND)", "CPA(I,2) = NY(ND)",
            "*GET,CPA(I,3),NODE,ND,CONT,PRES", "*ENDDO",
            "*CFOPEN,contact,csv", "*VWRITE,CPA(1,1),CPA(1,2),CPA(1,3)", "(3(E18.10,','))", "*CFCLOS",
        ]
    if m.export_mesh:
        lines += [
            "ESEL,S,TYPE,,1", "ESEL,R,MAT,,1", "NSLE,S", "*GET,NE,ELEM,0,COUNT", "*DIM,ELA,ARRAY,NE,4", "EL = 0",
            "*DO,I,1,NE", "EL = ELNEXT(EL)", "*DO,J,1,4", "ELA(I,J) = NELEM(EL,J)", "*ENDDO", "*ENDDO",
            "*CFOPEN,elements,csv", "*VWRITE,ELA(1,1),ELA(1,2),ELA(1,3),ELA(1,4)", "(4(F12.0,','))",
            "*CFCLOS",
            "NSLE,S,CORNER", "*GET,NN,NODE,0,COUNT", "*DIM,NDA,ARRAY,NN,4", "ND = 0",
            "*DO,I,1,NN", "ND = NDNEXT(ND)", "NDA(I,1) = ND", "NDA(I,2) = NX(ND)", "NDA(I,3) = NY(ND)",
            "*GET,NDA(I,4),NODE,ND,S,EQV", "*ENDDO",
            "*CFOPEN,nodes,csv", "*VWRITE,NDA(1,1),NDA(1,2),NDA(1,3),NDA(1,4)", "(4(E18.10,','))",
            "*CFCLOS",
        ]
    lines += ["FINISH", "/EXIT,NOSAVE", ""]
    return "\n".join(lines)


def _rows(path: Path) -> np.ndarray:
    with path.open(encoding="ascii") as handle:
        data = [[float(v) for v in row if v.strip()] for row in csv.reader(handle) if any(c.strip() for c in row)]
    return np.asarray(data, dtype=float)


def read_run(directory: Path | str) -> dict:
    """Arrays from the CSV files written by one solved deck."""
    d = Path(directory)
    s = _rows(d / "summary.csv")[0]
    run = {"reaction_fy_n": s[0], "peak_seqv_mpa": s[1], "peak_x_mm": s[2], "peak_y_mm": s[3],
           "peak_s1_mpa": s[4], "min_s3_mpa": s[5], "nodes": int(s[6]), "elements": int(s[7]),
           "peak_contact_pressure_mpa": s[8], "pin_uy_mm": s[9]}
    for name, key in (("ligament", "ligament"), ("net", "net"), ("hole", "hole"), ("contact", "contact"),
                      ("nodes", "mesh_nodes"), ("elements", "mesh_elements")):
        path = d / f"{name}.csv"
        if path.is_file():
            run[key] = _rows(path)
    return run


def _line(table: np.ndarray) -> dict:
    """Linearise a path table (x, y, s, SX, SY, SXY, SEQV): von Mises of Pm, Pm+Pb and peak."""
    distance = table[:, 2]
    tensors = np.zeros((len(distance), 6))
    tensors[:, 0], tensors[:, 1], tensors[:, 3] = table[:, 3], table[:, 4], table[:, 5]
    line = linearize(distance, tensors)
    pm = float(equivalent(line.membrane)[0])
    pmb = float(np.max(equivalent(line.membrane_bending)[0]))
    return {"length_mm": float(distance[-1] - distance[0]), "pm_mpa": pm, "pm_pb_mpa": pmb,
            "peak_mpa": float(np.max(table[:, 6])), "membrane_sx_mpa": float(line.membrane[0]),
            "membrane_sy_mpa": float(line.membrane[1])}


def metrics(model: PadeyeFe, run: Mapping) -> dict:
    """Section values from a read run; ``reaction_error`` checks the applied half load."""
    half_load = 500.0 * model.load_kn
    hole = run["hole"]
    angle = np.degrees(np.arctan2(hole[:, 1], hole[:, 0]))
    out = {
        "element_mm": model.element_mm, "load_model": model.load_model, "load_kn": model.load_kn,
        "nodes": run["nodes"], "elements": run["elements"],
        "reaction_error": abs(abs(run["reaction_fy_n"]) - half_load) / half_load,
        "peak_seqv_mpa": run["peak_seqv_mpa"], "peak_at_mm": [run["peak_x_mm"], run["peak_y_mm"]],
        "peak_angle_deg": float(math.degrees(math.atan2(run["peak_y_mm"], run["peak_x_mm"]))),
        "tearout": _line(run["ligament"]), "net": _line(run["net"]),
        "crown_sy_mpa": float(hole[np.argmax(angle), 4]),
        "hole_peak_seqv_mpa": float(np.max(hole[:, 6])),
        "hole_peak_angle_deg": float(angle[np.argmax(hole[:, 6])]),
    }
    if model.load_model == "contact":
        c = run["contact"]
        pressure = c[:, 2]
        theta = np.degrees(np.arctan2(c[:, 1], c[:, 0]))
        touching = theta[pressure > 0.01 * pressure.max()]
        out["peak_contact_pressure_mpa"] = float(pressure.max())
        out["contact_half_angle_deg"] = float(90.0 - touching.min())
        out["pin_uy_mm"] = run["pin_uy_mm"]
    return out


def change(values: list[float]) -> list[float | None]:
    """Relative change of each value from the previous (coarser) mesh; ``None`` for the first."""
    return [None] + [abs(b - a) / abs(b) if b else None for a, b in zip(values, values[1:])]


# ------------------------------------------------------------------ sketch (hand-written SVG)

_BLUE, _VERMILION, _GREEN, _ORANGE, _PURPLE, _INK = "#0072B2", "#D55E00", "#009E73", "#E69F00", "#CC79A7", "#172b3a"


def sketch_svg(plate_thickness_mm: float, pin_diameter_mm: float, hole_diameter_mm: float,
               outer_radius_mm: float, load_kn: float, load_label: str) -> str:
    """Dimensioned front and side view of the padeye: plate, hole, pin, load, check planes."""
    t, d, dh, rr = plate_thickness_mm, pin_diameter_mm, hole_diameter_mm, outer_radius_mm
    rh, rp = dh / 2.0, d / 2.0
    s = 1.0  # px per mm; the drawing is to scale
    cx, cy = 125.0, 150.0  # hole centre
    yc = cy - (rh - rp) * s  # pin centre, pin bearing on the hole crown (y up is negative)
    depth = 1.2 * rr  # drawn depth of the straight sides below the hole centre
    base = cy + depth * s
    x0, x1 = cx - rr * s, cx + rr * s

    def text(x, y, body, colour=_INK, anchor="middle", size=13, weight="normal"):
        return (f'<text x="{x:.1f}" y="{y:.1f}" fill="{colour}" font-size="{size}" '
                f'text-anchor="{anchor}" font-weight="{weight}">{body}</text>')

    def dim(xa, ya, xb, yb, label, colour=_INK, offset=(0.0, -4.0), anchor="middle"):
        mx, my = (xa + xb) / 2.0 + offset[0], (ya + yb) / 2.0 + offset[1]
        return (f'<line x1="{xa:.1f}" y1="{ya:.1f}" x2="{xb:.1f}" y2="{yb:.1f}" stroke="{colour}" '
                f'stroke-width="0.8" marker-start="url(#tick)" marker-end="url(#tick)"/>'
                + text(mx, my, label, colour, anchor, 12))

    outline = (f'M {x0:.1f} {base:.1f} L {x0:.1f} {cy:.1f} A {rr:.1f} {rr:.1f} 0 0 1 {x1:.1f} {cy:.1f} '
               f'L {x1:.1f} {base:.1f}')
    # tear-out ligament: hole crown to the top of the head; net section: hole side to plate edge
    lig_top, lig_bot = cy - rr * s, cy - rh * s
    parts = [
        '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 352 312" width="100%" '
        'role="img" aria-labelledby="padeye-sketch-title" font-family="Arial, sans-serif">',
        '<title id="padeye-sketch-title">Padeye sketch: plate, hole, pin, load and the checked sections'
        '</title>',
        '<defs><marker id="tick" viewBox="0 0 6 6" refX="3" refY="3" markerWidth="6" markerHeight="6" '
        'orient="auto"><path d="M3 0 L3 6" stroke="#172b3a" stroke-width="1"/></marker>'
        f'<marker id="arrow" viewBox="0 0 10 10" refX="5" refY="5" markerWidth="7" markerHeight="7" '
        f'orient="auto-start-reverse"><path d="M0 0 L10 5 L0 10 z" fill="{_VERMILION}"/></marker></defs>',
        # plate (front view)
        f'<path d="{outline} Z" fill="#cfe3f0" stroke="{_BLUE}" stroke-width="1.2">'
        '<title>Main plate, no cheek plates</title></path>',
        f'<path d="M {x0 - 6:.1f} {base:.1f} L {x1 + 6:.1f} {base:.1f}" stroke="{_INK}" stroke-width="1"/>',
        ''.join(f'<line x1="{x:.1f}" y1="{base:.1f}" x2="{x - 6:.1f}" y2="{base + 6:.1f}" stroke="{_INK}" '
                'stroke-width="0.8"/>' for x in np.arange(x0, x1 + 1, 12.0)),
        text(cx, base + 17, "fixed base (model: 2R below hole centre)", _INK, size=11),
        f'<circle cx="{cx:.1f}" cy="{cy:.1f}" r="{rh * s:.1f}" fill="#ffffff" stroke="{_BLUE}" '
        'stroke-width="1.2"><title>Pin hole</title></circle>',
        f'<circle cx="{cx:.1f}" cy="{yc:.1f}" r="{rp * s:.1f}" fill="#f3e3c2" stroke="{_ORANGE}" '
        'stroke-width="1.2"><title>Shackle pin bearing on the hole crown</title></circle>',
        # bearing arc on the loaded half of the hole
        f'<path d="M {cx - rh * s * 0.71:.1f} {cy - rh * s * 0.71:.1f} A {rh * s:.1f} {rh * s:.1f} 0 0 1 '
        f'{cx + rh * s * 0.71:.1f} {cy - rh * s * 0.71:.1f}" fill="none" stroke="{_PURPLE}" stroke-width="4">'
        '<title>Bearing: pin on the loaded hole surface (N001 P.2.7, 2.7-3 A.3)</title></path>',
        # net section
        f'<line x1="{cx + rh * s:.1f}" y1="{cy:.1f}" x2="{x1:.1f}" y2="{cy:.1f}" stroke="{_ORANGE}" '
        'stroke-width="3" stroke-dasharray="5 2"><title>Net section beside the hole (not a code check '
        'here; FEA only)</title></line>',
        f'<line x1="{x0:.1f}" y1="{cy:.1f}" x2="{cx - rh * s:.1f}" y2="{cy:.1f}" stroke="{_ORANGE}" '
        'stroke-width="3" stroke-dasharray="5 2"/>',
        # load: line of action through the pin centre, arrow above the head (sling side)
        f'<line x1="{cx:.1f}" y1="{yc:.1f}" x2="{cx:.1f}" y2="{lig_top - 4:.1f}" stroke="{_VERMILION}" '
        'stroke-width="1" stroke-dasharray="2 2"/>',
        f'<line x1="{cx:.1f}" y1="{lig_top - 4:.1f}" x2="{cx:.1f}" y2="18" stroke="{_VERMILION}" '
        f'stroke-width="2.2" marker-end="url(#arrow)"><title>Design load {load_kn:.1f} kN through the pin, '
        'in plane, along the axis</title></line>',
        # tear-out ligament
        f'<line x1="{cx:.1f}" y1="{lig_bot:.1f}" x2="{cx:.1f}" y2="{lig_top:.1f}" stroke="{_GREEN}" '
        'stroke-width="3" stroke-dasharray="5 2"><title>Tear-out section above the hole '
        '(N001 P.2.8, 2.7-3 A.4)</title></line>',
        text(cx + 8, 24, f"F = {load_kn:.1f} kN", _VERMILION, "start", 14, "bold"),
        text(cx + 8, 39, f"({load_label})", _VERMILION, "start", 11),
        # labels
        text(cx + 6, (lig_top + lig_bot) / 2.0 + 14, f"tear-out {rr - rh:g} mm", _GREEN, "start", 12, "bold"),
        text((cx + rh * s + x1) / 2.0, cy + 15, f"net {rr - rh:g} mm", _ORANGE, "middle", 12, "bold"),
        text(cx - rh * s * 0.72 - 3, cy - rh * s * 0.80, "bearing", _PURPLE, "end", 12, "bold"),
        text(cx, yc + 20, f"pin \u2300{d:g}", _INK, size=12),
        # dimensions
        dim(cx, cy + rh * s + 12, cx + rr * s, cy + rh * s + 12, f"R = {rr:g}", offset=(0, -3)),
        dim(cx - rh * s, cy + rh * s + 30, cx + rh * s, cy + rh * s + 30, f"hole \u2300{dh:g}",
            offset=(0, 14)),
        text(cx, cy + rh * s + 62, f"clearance {dh - d:g} mm on diameter", _INK, size=11),
        # side view: thickness
        f'<rect x="{285:.1f}" y="{cy - rr * s:.1f}" width="{t * s:.1f}" height="{(rr + depth) * s:.1f}" '
        f'fill="#cfe3f0" stroke="{_BLUE}" stroke-width="1.2"><title>Side view: plate thickness</title></rect>',
        f'<rect x="{285 - 8:.1f}" y="{yc - rp * s:.1f}" width="{t * s + 16:.1f}" height="{2 * rp * s:.1f}" '
        f'fill="none" stroke="{_ORANGE}" stroke-width="1" stroke-dasharray="3 2"/>',
        dim(285, cy - rr * s - 8, 285 + t * s, cy - rr * s - 8, f"t = {t:.3f}", offset=(0, -5)),
        text(285 + t * s / 2.0, base + 17, "side view,", _INK, size=11),
        text(285 + t * s / 2.0, base + 30, "no cheek plates", _INK, size=11),
        "</svg>",
    ]
    return "".join(parts)


# ------------------------------------------------------------------ report parts from results.json

N001_CODE, D273_CODE = "DNVGL-ST-N001 (2016-06)", "DNV 2.7-3 (2011-05)"
_SHORT = {N001_CODE: "N001", D273_CODE: "2.7-3"}


def _finest(results: Mapping, code: str, model: str) -> dict:
    ladder = [r for r in results["runs"] if r["code"] == code and r["load_model"] == model]
    return min(ladder, key=lambda r: r["element_mm"])


def section_utilisation(run: Mapping, limit_mpa: float) -> dict:
    """ASME VIII-2 5.2.2 format with S = ``limit_mpa``: Pm <= S and Pm + Pb <= 1.5S on both lines."""
    labels = {"tearout": "tear-out", "net": "net section"}
    parts = {f"{labels[name]} Pm": run[name]["pm_mpa"] / limit_mpa for name in labels}
    parts.update({f"{labels[name]} Pm+Pb": run[name]["pm_pb_mpa"] / (1.5 * limit_mpa) for name in labels})
    governing = max(parts, key=parts.get)
    return {"parts": parts, "governing": governing, "value": parts[governing]}


def _code_checks(result: Mapping) -> dict[str, list[dict]]:
    from digitalmodel.code_sensitivity.runners import _padeye
    from digitalmodel.lifting_lug import code_checks as cc

    padeye = _padeye(result["inputs"])
    out = {}
    for r in result["codes"]:
        if not r["available"]:
            continue
        load = r["steps"]["design load"]["value"]
        out[r["code"]] = (cc.n001_checks(padeye, load, result["inputs"]["padeye_use"]) if r["code"] == N001_CODE
                          else cc.dnv_273_checks(padeye, load))
    return out


def report_parts(results: Mapping, result: Mapping, contour_png: bytes | None = None) -> dict:
    """``render_report`` keywords for the padeye: FEA rows, detail, solved deck, picture, improvements."""
    from dataclasses import replace

    from digitalmodel.common.limits import within_limit
    from .fea_capacity import FEA, PADEYE_ROWS, CapacityRow, FeaPreparation
    from .report import FeaDetail, Figure

    inputs = result["inputs"]
    fy = inputs["yield_strength_mpa"]
    codes = {r["code"]: r for r in result["codes"] if r["available"]}
    checks = _code_checks(result)
    contact = {c: _finest(results, c, "contact") for c in codes}
    cosine = _finest(results, N001_CODE, "cosine")
    h = contact[N001_CODE]["element_mm"]
    rows, util = [], {}
    for code, r in codes.items():
        run, limit = contact[code], r["steps"]["allowable stress"]["value"]
        u = section_utilisation(run, limit)
        util[code] = u
        evidence = (f"{run['program']} batch MAPDL, {run['deck']} (SHA-256 {run['deck_sha256'][:16]}...), "
                    f"{run['errors']} errors, solved {results['solved']}; mesh {run['element_mm']:g} mm, "
                    f"change from previous mesh {100 * run['change']['tearout.pm_pb_mpa']:.2f} %")
        rows.append(CapacityRow(
            FEA, f"ASME BPVC VIII-2 (2021) Part 5, 5.2.2 elastic stress analysis, format only; "
                 f"S = {_SHORT[code]} stress limit {limit:.4g} MPa",
            f"Linear elastic plane-stress FE, elastic pin, frictionless contact, at the {_SHORT[code]} "
            f"design load {r['steps']['design load']['value']:.1f} kN; linearised on the tear-out "
            "line above the hole and the net section beside it",
            "Pm <= S; PL + Pb <= 1.5S (5.2.2); S is the code's stress limit, not an ASME II-D value",
            "digitalmodel.code_sensitivity.padeye_fea.apdl_deck and metrics",
            value=u["value"], verdict=within_limit(u["value"], 1.0), evidence=evidence))
        rows.append(CapacityRow(
            FEA, f"Screen only (not a code capacity): peak von Mises / {_SHORT[code]} stress limit",
            "Same model: largest nodal von Mises stress in the plate",
            "No limit: an elastic peak above yield marks local yielding, not failure",
            "digitalmodel.code_sensitivity.padeye_fea.metrics",
            value=run["peak_seqv_mpa"] / limit, evidence=evidence))
    nonlinear = "linear elastic model solved only; elastic-plastic solve not run"
    for row in PADEYE_ROWS:
        if row.kind == FEA and ("5.2.2" in row.basis or row.basis.startswith("Screen only")):
            continue
        rows.append(replace(row, status=row.status.replace("no solved FE model", nonlinear))
                    if row.kind == FEA else row)

    def cell_code(code, name):
        c = next(c for c in checks[code] if c["name"] == name)
        return f"{c['demand_mpa']:.0f} / {c['allowable_mpa']:.0f} MPa; U = {c['utilization']:.3f}"

    def cell_fea(code, kind):
        run, limit = contact[code], codes[code]["steps"]["allowable stress"]["value"]
        if kind == "bearing":
            return (f"peak contact {run['peak_contact_pressure_mpa']:.0f} MPa over "
                    f"\u00b1{run['contact_half_angle_deg']:.0f}\u00b0; p / limit = "
                    f"{run['peak_contact_pressure_mpa'] / limit:.2f}")
        if kind == "peak":
            return f"{run['peak_seqv_mpa']:.0f} MPa = {run['peak_seqv_mpa'] / fy:.2f} x yield"
        line = run[kind]
        return (f"Pm {line['pm_mpa']:.0f}, Pm+Pb {line['pm_pb_mpa']:.0f} MPa; "
                f"Pm/S {line['pm_mpa'] / limit:.3f}, (Pm+Pb)/1.5S {line['pm_pb_mpa'] / (1.5 * limit):.3f}")

    n, d = N001_CODE, D273_CODE
    comparison = (
        ("Check", "N001 code", "FEA at N001 load", "2.7-3 code", "FEA at 2.7-3 load"),
        ("Bearing at the hole", cell_code(n, "pin_bearing"), cell_fea(n, "bearing"),
         cell_code(d, "pin_bearing"), cell_fea(d, "bearing")),
        ("Tear-out above the hole", cell_code(n, "shear_tearout"), cell_fea(n, "tearout"),
         cell_code(d, "shear_tearout"), cell_fea(d, "tearout")),
        ("Net section beside the hole", "not checked by the code", cell_fea(n, "net"),
         "not checked by the code", cell_fea(d, "net")),
        ("Peak stress in the plate", "not checked by the code", cell_fea(n, "peak"),
         "not checked by the code", cell_fea(d, "peak")),
        ("Governing utilisation", f"{codes[n]['value']:.3f}, {'PASS' if codes[n]['verdict'] else 'FAIL'}",
         f"{util[n]['value']:.3f} ({util[n]['governing']}), {'PASS' if within_limit(util[n]['value'], 1.0) else 'FAIL'}",
         f"{codes[d]['value']:.3f}, {'PASS' if codes[d]['verdict'] else 'FAIL'}",
         f"{util[d]['value']:.3f} ({util[d]['governing']}), {'PASS' if within_limit(util[d]['value'], 1.0) else 'FAIL'}"),
    )
    header = ("Load model", "Mesh (mm)", "Elements", "Peak von Mises (MPa)", "Tear-out Pm+Pb (MPa)",
              "Tear-out Pm (MPa)", "Net Pm+Pb (MPa)", "Peak contact (MPa)", "Reaction error")

    def pct(run, key):
        c = run.get("change", {}).get(key)
        return "" if c is None else f" ({100 * c:.2f} %)"

    convergence = [header]
    for model in ("contact", "cosine"):
        for run in sorted((r for r in results["runs"] if r["code"] == n and r["load_model"] == model),
                          key=lambda r: -r["element_mm"]):
            convergence.append((
                "pin contact" if model == "contact" else "cosine pressure", f"{run['element_mm']:g}",
                f"{run['elements']}", f"{run['peak_seqv_mpa']:.1f}{pct(run, 'peak_seqv_mpa')}",
                f"{run['tearout']['pm_pb_mpa']:.1f}{pct(run, 'tearout.pm_pb_mpa')}",
                f"{run['tearout']['pm_mpa']:.1f}{pct(run, 'tearout.pm_mpa')}",
                f"{run['net']['pm_pb_mpa']:.1f}{pct(run, 'net.pm_pb_mpa')}",
                (f"{run['peak_contact_pressure_mpa']:.1f}{pct(run, 'peak_contact_pressure_mpa')}"
                 if model == "contact" else "—"),
                f"{100 * run['reaction_error']:.3f} %"))
    cn = contact[n]
    worst = max(abs(cn["change"][k]) for k in cn["change"] if cn["change"][k] is not None)
    load_n = codes[n]["steps"]["design load"]["value"]
    t, dh, rr = inputs["plate_thickness_mm"], inputs["hole_diameter_mm"], inputs["outer_radius_mm"]
    nominal = 1000.0 * load_n / (2.0 * (rr - dh / 2.0) * t)
    headline = (
        f"FEA (linear elastic, elastic pin in the {dh - inputs['pin_diameter_mm']:g} mm clearance hole, "
        f"{h:g} mm mesh, last refinement changes each value by {100 * worst:.1f} % or less): utilisation "
        f"{util[n]['value']:.3f} at the N001 design load and {util[d]['value']:.3f} at the 2.7-3 load "
        f"(ASME VIII-2 5.2.2 format with the code stress limit as S; governing: {util[n]['governing']} "
        "on the line above the hole). "
        f"The elastic peak at the hole, {cn['peak_seqv_mpa']:.0f} MPa, exceeds yield ({fy:g} MPa), so the "
        "FEA capacity needs an elastic-plastic solve; see page 2.")
    findings = (
        f"Pin clearance concentrates the bearing: contact covers about \u00b1{cn['contact_half_angle_deg']:.0f}\u00b0 "
        f"of the hole crown, not the \u00b190\u00b0 of a cosine pressure, with a peak contact pressure of "
        f"{cn['peak_contact_pressure_mpa']:.0f} MPa at the N001 load. The N001 bearing formula gives "
        f"{next(c for c in checks[n] if c['name'] == 'pin_bearing')['demand_mpa']:.0f} MPa (it includes the "
        "single-lift factor beta = 0.5) and 2.7-3 gives "
        f"{next(c for c in checks[d] if c['name'] == 'pin_bearing')['demand_mpa']:.0f} MPa at its higher load.",
        f"The ligament above the hole works in bending: Pm+Pb is {cn['tearout']['pm_pb_mpa'] / cn['tearout']['pm_mpa']:.2f} "
        f"times Pm. Its Pm+Pb, {cn['tearout']['pm_pb_mpa']:.0f} MPa, governs the FEA screen; the codes' tear-out "
        "formula is a single average stress and does not separate bending.",
        f"The highest stress is on the hole flank about {cn['peak_angle_deg']:.0f}\u00b0 above the horizontal "
        f"through the hole centre: {cn['peak_seqv_mpa']:.0f} MPa, {cn['peak_seqv_mpa'] / nominal:.2f} times the net-section "
        f"nominal stress P / (2 (R - D/2) t) = {nominal:.0f} MPa. Local yielding at the hole is expected at "
        "the design load; neither code locates it.",
        f"The net section beside the hole carries a membrane stress of {cn['net']['pm_mpa']:.0f} MPa, "
        f"{100 * abs(cn['net']['pm_mpa'] / nominal - 1):.1f} % from the hand nominal {nominal:.0f} MPa; this "
        "section is not checked by either code in digitalmodel (lifting_lug.code_checks NOT_CHECKED).",
        f"The load model matters more than the mesh: a cosine pressure under-predicts the tear-out Pm+Pb by "
        f"{100 * (1 - cosine['tearout']['pm_pb_mpa'] / cn['tearout']['pm_pb_mpa']):.0f} % and the peak by "
        f"{100 * (1 - cosine['peak_seqv_mpa'] / cn['peak_seqv_mpa']):.0f} % against the pin-contact model, "
        "while mesh refinement from 2 mm to 1 mm changes either by under 1 %.",
    )
    limits = (
        f"Stresses above yield ({fy:g} MPa) are elastic values: the plate yields at the hole and "
        "redistributes load, so these stresses are not capacity. Capacity needs the elastic-plastic or "
        "limit-load rows (ASME 5.2.3, 5.2.4; DNV-RP-C208), which are not solved.",
        "Contact makes the response non-linear in load: each code's load is solved separately; values "
        "cannot be scaled between loads. The material is linear.",
        "Plane stress in 2D: no through-thickness variation, no pin bending, no out-of-plane load (3 % of "
        "the sling force in both codes), no cheek plates and no welds.",
        f"The fixed base {2 * rr:g} mm (2R) below the hole centre and the straight sides are modelling choices; "
        "the codes fix only the head. Frictionless contact, an elastic steel pin and a centred load are assumed.",
        "Classifying the bearing compression on the tear-out line as primary stress is a choice that raises "
        "the tear-out Pm; S is the code's stress limit, because ASME II-D gives no S for this steel in digitalmodel.",
    )
    detail = FeaDetail(
        headline=headline,
        method=(f"Model: half of the padeye about the load axis, PLANE183 plane stress, t = {t:.3f} mm, "
                f"E = 210000 MPa, nu = 0.3, base fixed 2R below the hole centre. Pin: elastic steel disc of "
                f"diameter {inputs['pin_diameter_mm']:g} mm in the {dh:g} mm hole, frictionless contact "
                "(CONTA172/TARGE169). Check model: cosine pressure on the loaded half of the hole. Mesh ladder "
                "8, 4, 2, 1 mm on the hole, pin and both lines (4h elsewhere). "
                f"Solved with {cn['program']} batch MAPDL on {results['solved']}."),
        comparison=comparison,
        comparison_caption=(
            "Code cells: formula stress / code stress limit and the code's utilisation (bearing squared, "
            "as the code defines it). FEA cells: values on the 1 mm pin-contact mesh at the same code's "
            "design load; S = that code's stress limit. Pm and Pm+Pb are von Mises values of the linearised "
            "stress (digitalmodel.solvers.calculix.stress_linearization)."),
        convergence=tuple(convergence),
        convergence_caption=(
            f"Values at the N001 design load {load_n:.1f} kN; brackets: change from the previous (coarser) mesh. "
            "Reaction error: base reaction against the applied half load."),
        findings=findings, limits=limits,
        contour=(Figure("Von Mises stress, pin contact, N001 design load, 1 mm mesh, mirrored about the load "
                        "axis; orange line 355 MPa. Values in the convergence table.",
                        png=contour_png, link="fea-convergence") if contour_png else None))
    deck_run = contact[N001_CODE]
    deck_path = Path(__file__).resolve().parents[3] / "docs/domains/lifting/padeye-fea" / deck_run["deck"]
    model = PadeyeFe(t, inputs["pin_diameter_mm"], dh, rr, load_n, h, "contact", export_mesh=True)
    text = apdl_deck(model)
    if deck_path.is_file() and deck_path.read_text(encoding="ascii") != text:
        raise ValueError(f"{deck_path} differs from the deck this module writes")
    preparation = FeaPreparation(
        "digitalmodel.code_sensitivity.padeye_fea.apdl_deck", Path(deck_run["deck"]).name, text,
        (f"Geometry of the code checks: t = {t:.3f} mm, pin {inputs['pin_diameter_mm']:g} mm, hole {dh:g} mm, "
         f"R = {rr:g} mm, no cheek plates.",
         f"Load: the N001 design load {load_n:.1f} kN, in plane along the axis, through the pin centre.",
         "Base fixed 2R below the hole centre; this depth is a modelling choice, not a code input.",
         "Ladder 8, 4, 2, 1 mm; the 2.7-3 load is solved with its own decks (docs/domains/lifting/padeye-fea/decks)."))
    picture = Figure(
        "Padeye of the code checks, to scale: plate, hole, pin, N001 design load and the sections checked "
        "(bearing, tear-out) and the FEA-only net section. Values in the FEA comparison on page 2.",
        svg=sketch_svg(t, inputs["pin_diameter_mm"], dh, rr, load_n, "N001 design load"),
        link="fea-comparison")
    return {"fea": tuple(rows), "fea_detail": detail, "preparation": preparation, "picture": picture}


IMPROVEMENTS = (
    "Add the elastic-plastic rung (ASME VIII-2 5.2.3 limit load and 5.2.4 elastic-plastic; DNV-RP-C208) "
    "to the same deck generator, so the FEA column states a capacity and not an elastic screen.",
    "Add a 3D solid padeye with cheek plates, welds and the out-of-plane load, so the checks both codes "
    "require and digitalmodel does not run (out-of-plane load, cheek welds, stress below the hole) get FE coverage.",
    "Run FE ladders through the ecosystem's licensed-run contract (fail-closed MAPDL runner with receipts) "
    "instead of a per-report script, and keep a CalculiX twin of each deck for a cross-solver check on "
    "machines without a licence.",
    "Implement ASME BTH-1 pinned connections and an ASME II-D S for the padeye steel, so the code-not-held "
    "row closes and the FE screen no longer borrows the code stress limit as S.",
    "Let every module supply a dimensioned sketch from its inputs, and add a headless A4 print check to CI "
    "so page fit is tested on each change rather than by hand.",
)
