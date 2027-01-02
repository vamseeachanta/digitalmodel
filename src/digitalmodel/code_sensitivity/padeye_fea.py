"""Padeye FEA for the code-spread report: APDL deck, result reader, linearisation, limit load, pictures.

The model is the padeye of the ``lifting_padeye`` code checks (DNVGL-ST-N001 P.2.7/P.2.8 and
DNV 2.7-3 A.3/A.4): a round-head plate of outer radius R about the pin hole, straight sides
down to a fixed base, no cheek plates, loaded in plane along the plate axis.

* Half model about the load axis (UX = 0 on x = 0), PLANE183 plane stress with thickness,
  elastic steel (bilinear plate in the elastic-plastic solve), units N, mm, MPa. The base is
  fixed ``base_depth_mm`` below the hole centre (default 2R); that depth is a modelling choice,
  not a code input.
* ``load_model="cosine"``: radial pressure p0 cos(phi) on the loaded half of the hole,
  phi from the load axis, p0 = 2F / (pi r t). The problem is linear.
* ``load_model="contact"``: an elastic pin of the code pin diameter, frictionless contact
  (CONTA172/TARGE169, augmented Lagrange) with the hole clearance of the code inputs.
  Contact makes the solve non-linear in the load; the material stays linear.

* Elastic-plastic (``yield_mpa`` set, r4): the plate is bilinear (yield, tangent modulus), the pin
  stays elastic, small displacement. The load is applied by force to ``load_kn``, then the pin is
  driven ``pin_travel_mm`` further by displacement; every substep is written to the
  load-displacement curve. The committed curves flatten; the two 1 mm curves end at their largest load,
  so no step past their peak is recorded. A coarser curve may peak a little before the end and fall
  slightly while still flat (the 2 mm zero-tangent check). ``limit_load`` reads the plateau of the curve
  in the ASME VIII-2 5.2.3 format.

``apdl_deck`` writes the deck; ``read_run`` reads the CSV files the deck writes; ``metrics``
linearises the stresses on the two sections the codes check (ligament above the hole for
tear-out, net section beside the hole) and reads the bearing values at the hole;
``plastic_record`` keeps an elastic-plastic run for results.json.
Nothing here needs a licence; running the deck needs MAPDL.
"""
from __future__ import annotations

import csv
import math
import numbers
from dataclasses import dataclass
from pathlib import Path
from typing import Mapping

import numpy as np

from digitalmodel.common import validate as _v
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
    # elastic-plastic: bilinear plate (pin stays elastic), force to load_kn, then pin displacement
    yield_mpa: float | None = None
    tangent_mpa: float = 0.0
    pin_travel_mm: float = 3.0  # pin displacement beyond the load_kn point, to pass the limit load
    travel_substeps: int = 150

    def __post_init__(self) -> None:
        if self.load_model not in LOAD_MODELS:
            raise ValueError(f"load_model must be one of {LOAD_MODELS}")
        for name in ("plate_thickness_mm", "pin_diameter_mm", "hole_diameter_mm", "outer_radius_mm",
                     "load_kn", "element_mm", "youngs_modulus_mpa", "pin_travel_mm"):
            _v.positive(name, getattr(self, name))
        if not -1 < _v.finite("poisson", self.poisson) < 0.5:
            raise ValueError("poisson must lie in (-1, 0.5)")
        if self.base_depth_mm is not None:
            _v.positive("base_depth_mm", self.base_depth_mm)
        if (not isinstance(self.travel_substeps, numbers.Integral)
                or isinstance(self.travel_substeps, (bool, np.timedelta64)) or self.travel_substeps < 10):
            raise ValueError("travel_substeps must be an integer of at least 10")
        if _v.non_negative("tangent_mpa", self.tangent_mpa) >= self.youngs_modulus_mpa:
            raise ValueError("tangent_mpa must lie in [0, E)")
        if self.yield_mpa is not None:
            if self.load_model != "contact":
                raise ValueError("the elastic-plastic solve uses the pin-contact model")
            _v.positive("yield_mpa", self.yield_mpa)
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
    def plastic(self) -> bool:
        return self.yield_mpa is not None

    @property
    def name(self) -> str:
        kind = f"{self.load_model}_ep{self.tangent_mpa:g}" if self.plastic else self.load_model
        if self.plastic and self.yield_mpa != YIELD_MPA:
            kind += f"_fy{self.yield_mpa:g}"
        return f"padeye_{kind}_h{self.element_mm:g}mm_{self.load_kn:.0f}kN".replace(".", "p")


def _f(value: float) -> str:
    return repr(float(value))


def apdl_deck(model: PadeyeFe) -> str:
    """The complete batch MAPDL input for ``model``; it writes summary, path and hole CSV files."""
    m = model
    contact = m.load_model == "contact"
    material = ("bilinear plate (pin elastic); force to the load, then pin displacement past the limit load."
                if m.plastic else "linear elastic.")
    lines = [
        "/BATCH",
        f"! {m.name}: written by digitalmodel.code_sensitivity.padeye_fea; units N, mm, MPa",
        f"! Half model about the load axis; PLANE183 plane stress with thickness; {material}",
        "/NOPR", f"/TITLE,{m.name}", "/PREP7",
        f"T = {_f(m.plate_thickness_mm)}", f"R = {_f(m.outer_radius_mm)}",
        f"RH = {_f(m.hole_diameter_mm / 2.0)}", f"RP = {_f(m.pin_diameter_mm / 2.0)}",
        "YC = RH-RP", f"H = {_f(m.depth_mm)}", f"ES = {_f(m.element_mm)}",
        f"FH = {_f(500.0 * m.load_kn)}", "TOL = 1.0E-3*RH",
        "ET,1,PLANE183,,,3", "R,1,T",
        f"MP,EX,1,{_f(m.youngs_modulus_mpa)}", f"MP,PRXY,1,{_f(m.poisson)}",
        f"MP,EX,2,{_f(m.youngs_modulus_mpa)}", f"MP,PRXY,2,{_f(m.poisson)}",
    ]
    if m.plastic:
        lines += ["! bilinear isotropic hardening of the plate: yield and tangent modulus",
                  "TB,BISO,1,1,2", f"TBDATA,1,{_f(m.yield_mpa)},{_f(m.tangent_mpa)}"]
    lines += [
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
        ]
        if m.plastic:
            n = m.travel_substeps
            lines += [
                "OUTRES,ALL,ALL",
                "! step 1 closes the contact; step 2 applies the load by force; step 3 holds the pin",
                "! where step 2 left it; step 4 drives the pin on by displacement, past the limit load",
                "D,NPC,UY,1.0E-3", "NSUBST,2,10,2", "SOLVE",
                "DDELE,NPC,UY", "F,NPC,FY,FH", "NSUBST,20,200,10", "SOLVE",
                "*GET,U2,NODE,NPC,U,Y", "FDELE,NPC,FY", "D,NPC,UY,U2", "NSUBST,1,10,1", "SOLVE",
                f"D,NPC,UY,U2+{_f(m.pin_travel_mm)}", f"NSUBST,{n},{10 * n},{n}", "SOLVE", "FINISH",
            ]
        else:
            lines += [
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
    plate = ["ESEL,S,TYPE,,1", "ESEL,R,MAT,,1", "NSLE,S"]
    if m.plastic:
        # load-displacement curve: every converged substep; the summary below is at the load (step 2)
        lines += [
            "/POST1", "SET,LAST", "*GET,NSET,ACTIVE,0,SET,NSET", "*DIM,CUR,ARRAY,NSET,8",
            *plate, "NTOP = NODE(0,R,0)", "NCR = NODE(0,RH,0)", "ALLSEL",
            "*DO,I,1,NSET", "SET,,,,,,,I",
            "*GET,TI,ACTIVE,0,SET,TIME", "*GET,LSI,ACTIVE,0,SET,LSTP",
            *plate, "NSEL,R,LOC,Y,-H-TOL,-H+TOL", "FSUM", "*GET,RYI,FSUM,0,ITEM,FY",
            *plate, "NSORT,S,EQV", "*GET,SMI,SORT,0,MAX", "NSORT,EPPL,EQV", "*GET,EPI,SORT,0,MAX", "NUSORT",
            "CUR(I,1) = TI", "CUR(I,2) = LSI", "CUR(I,3) = RYI", "CUR(I,4) = UY(NPC)", "CUR(I,5) = UY(NTOP)",
            "CUR(I,6) = UY(NCR)", "CUR(I,7) = SMI", "CUR(I,8) = EPI", "ALLSEL", "*ENDDO",
            "*CFOPEN,curve,csv",
            "*VWRITE,CUR(1,1),CUR(1,2),CUR(1,3),CUR(1,4),CUR(1,5),CUR(1,6),CUR(1,7),CUR(1,8)",
            "(8(E18.10,','))", "*CFCLOS",
            "SET,2,LAST", "ALLSEL",
        ]
    else:
        lines += ["/POST1", "SET,LAST", "ALLSEL"]
    lines += [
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
    if m.export_mesh and not m.plastic:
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
    if m.plastic:
        # nodal von Mises and equivalent plastic strain at the load (nodes) and at the last set (nodes_limit)
        def nodal(file: str) -> list[str]:
            return [*plate, "NSLE,S,CORNER", "*GET,NN,NODE,0,COUNT", "*DEL,NDA,,NOPR", "*DIM,NDA,ARRAY,NN,5",
                    "ND = 0", "*DO,I,1,NN", "ND = NDNEXT(ND)", "NDA(I,1) = ND", "NDA(I,2) = NX(ND)",
                    "NDA(I,3) = NY(ND)", "*GET,NDA(I,4),NODE,ND,S,EQV", "*GET,NDA(I,5),NODE,ND,EPPL,EQV",
                    "*ENDDO", f"*CFOPEN,{file},csv",
                    "*VWRITE,NDA(1,1),NDA(1,2),NDA(1,3),NDA(1,4),NDA(1,5)", "(5(E18.10,','))", "*CFCLOS"]

        def strain_path(name: str, start: str, end: str) -> list[str]:
            tag = name[:3].upper()  # path and table names stay within 8 characters
            return [*plate, f"PATH,{tag}L,2,30,{NDIV}", f"PPATH,1,,{start}", f"PPATH,2,,{end}",
                    "PDEF,SEQ,S,EQV", "PDEF,EPQ,EPPL,EQV", f"PAGET,{tag}P,TABLE",
                    f"*CFOPEN,{name}_limit,csv",
                    f"*VWRITE,{tag}P(1,1),{tag}P(1,2),{tag}P(1,4),{tag}P(1,5),{tag}P(1,6)",
                    "(5(E18.10,','))", "*CFCLOS"]

        if m.export_mesh:
            lines += [*plate, "*GET,NE,ELEM,0,COUNT", "*DIM,ELA,ARRAY,NE,4", "EL = 0",
                      "*DO,I,1,NE", "EL = ELNEXT(EL)", "*DO,J,1,4", "ELA(I,J) = NELEM(EL,J)", "*ENDDO", "*ENDDO",
                      "*CFOPEN,elements,csv", "*VWRITE,ELA(1,1),ELA(1,2),ELA(1,3),ELA(1,4)", "(4(F12.0,','))",
                      "*CFCLOS", *nodal("nodes")]
        lines += ["SET,LAST", "ALLSEL", *strain_path("ligament", "0,RH,0", "0,R,0"),
                  *strain_path("net", "RH,0,0", "R,0,0")]
        if m.export_mesh:
            lines += nodal("nodes_limit")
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
                      ("nodes", "mesh_nodes"), ("elements", "mesh_elements"), ("curve", "curve"),
                      ("ligament_limit", "ligament_limit"), ("net_limit", "net_limit"),
                      ("nodes_limit", "mesh_nodes_limit")):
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


# ------------------------------------------------------------------ elastic-plastic solve (r4)

YIELD_MPA = 355.0
TANGENT_MPA = 21.0  # E / 10000: a model choice (bilinear, near-perfectly plastic); 5.2.3 asks for a zero tangent
PIN_TRAVEL_MM = 6.0  # pin displacement beyond the N001 load point; the curve is flat well before the end
TRAVEL_SUBSTEPS = 150
PLASTIC_LADDER_MM = (4.0, 2.0, 1.0)
PLATEAU_TRAVEL_MM = 1.0  # the largest load is accepted when every load over the last 1 mm of pin
PLATEAU_TOLERANCE = 0.005  # travel, and the largest load itself, lie within 0.5 % of each other
ASME_LOAD_FACTOR = 1.5  # the ASME VIII-2 5.2.3 load factor, used here for a conditional comparison only
# ASME S = min(Su / 2.4, Sy / 1.5). Su / 2.4 governs below Su = 2.4 x 2/3 x fy (568 MPa at fy 355 MPa);
# that is where yield stops governing, not where a ratio reaches 1. With the minimum tensile strength
# of S355 at this thickness, 470 MPa (EN 10025-2, 3-100 mm), 1.5S = 1.5 x 470 / 2.4.
SU_MIN_MPA = 470.0
# EN 10025-2 S355 minimum yield for 40 < t <= 63 mm; the case keeps 355 MPa as its stated input.
YIELD_50MM_MPA = 335.0
YIELD_15S_SU_MPA = 1.5 * SU_MIN_MPA / 2.4  # 293.75 MPa


def _sig(value: float, digits: int = 6) -> float:
    return float(f"{value:.{digits}g}")


def plastic_record(model: PadeyeFe, run: Mapping) -> dict:
    """The JSON record of one elastic-plastic run: the curve, the state at the load, strains at the end.

    Curve rows are converged substeps: total load (both halves, kN), pin-centre, head-top and
    hole-crown displacement (mm), largest nodal von Mises (MPa) and equivalent plastic strain.
    Values are kept to six significant figures.
    """
    curve = run["curve"]
    rows = [[_sig(2.0 * abs(r[2]) / 1000.0), _sig(r[3]), _sig(r[4]), _sig(r[5]), _sig(r[6]), _sig(r[7]),
             int(r[1])] for r in curve]

    def path(table):
        return [[_sig(t[2]), _sig(t[3]), _sig(max(t[4], 0.0))] for t in table[::5]]

    return {
        "element_mm": model.element_mm, "load_kn": model.load_kn, "yield_mpa": model.yield_mpa,
        "tangent_mpa": model.tangent_mpa, "pin_travel_mm": model.pin_travel_mm,
        "nodes": run["nodes"], "elements": run["elements"],
        "reaction_error": abs(abs(run["reaction_fy_n"]) - 500.0 * model.load_kn) / (500.0 * model.load_kn),
        "at_load": {"peak_seqv_mpa": _sig(run["peak_seqv_mpa"]),
                    "max_epeq": _sig(rows[_last_of_step(rows, 2)][5])},
        "curve_columns": ["load_kn", "pin_uy_mm", "head_uy_mm", "crown_uy_mm", "max_seqv_mpa", "max_epeq",
                          "load_step"],
        "curve": rows,
        "limit_paths_columns": ["s_mm", "seqv_mpa", "epeq"],
        "ligament_at_end": path(run["ligament_limit"]), "net_at_end": path(run["net_limit"]),
    }


def _last_of_step(rows, step: int) -> int:
    return max(i for i, r in enumerate(rows) if r[6] == step)


def limit_load(record: Mapping) -> dict:
    """Limit load of one elastic-plastic run: the largest load on the curve, if the curve ends flat.

    Flat means every load over the last ``PLATEAU_TRAVEL_MM`` of pin travel, and the largest load on
    the whole curve, lie within ``PLATEAU_TOLERANCE`` of the largest of them: the whole window is
    checked, not its two ends, and the credited load must be on the plateau. Load (kN) and pin
    travel (mm) must be finite nonnegative reals. If either check fails, ``limit_kn`` is ``None``.
    This model uses its own stopping rule for the comparison with ASME 5.2.3.
    """
    if "curve" not in record:
        raise ValueError("the record has no curve")
    rows = list(record["curve"])
    if any(len(r) < 2 for r in rows):
        raise ValueError("each curve row needs the load and the pin displacement")
    none = {"limit_kn": None, "plateau_change": None, "plateau_travel_mm": None, "pin_uy_mm": None,
            "end_kn": None}
    if not rows:
        return none
    try:
        curve = _v.non_negative_values("load and pin travel", [r[:2] for r in rows])
    except ValueError:
        return none
    load, u = curve[:, 0], curve[:, 1]
    back = np.nonzero(u <= u[-1] - PLATEAU_TRAVEL_MM)[0]
    if not len(back):
        return none
    window = load[back[-1]:]
    peak = int(np.argmax(load))
    top = float(load[peak])
    if top <= 0.0:
        return none
    plateau = float((top - window.min()) / top)
    return {"limit_kn": top if plateau < PLATEAU_TOLERANCE else None,
            "plateau_change": plateau, "plateau_travel_mm": float(u[-1] - u[back[-1]]),
            "pin_uy_mm": float(u[peak]), "end_kn": float(load[-1])}


def at_load(record: Mapping, load_kn: float, column: str) -> float | None:
    """Read a named column at a finite nonnegative load on the rising branch.

    Curve loads and equivalent plastic strains must be finite nonnegative reals.
    Other readings must be finite reals. Return None without an exact sample
    or two adjacent valid samples bracketing the load.
    """
    columns = record.get("curve_columns", ())
    if not isinstance(columns, (list, tuple)) or not isinstance(column, str) or column not in columns:
        return None
    k = columns.index(column)
    rows = record.get("curve", ())
    read = _v.non_negative if column == "max_epeq" else _v.finite
    try:
        target = _v.non_negative("load_kn", load_kn)
        loads = _v.non_negative_values("curve loads", [r[0] for r in rows])
        for i, load in enumerate(loads[:np.argmax(loads) + 1]):
            # A missing column can shift the load-step number into the strain slot.
            if load == target:
                return read(column, rows[i][k]) if len(rows[i]) == len(columns) else None
            if i and loads[i - 1] < target < load:
                if len(rows[i - 1]) != len(columns) or len(rows[i]) != len(columns):
                    return None
                a = read(column, rows[i - 1][k])
                b = read(column, rows[i][k])
                w = float((target - loads[i - 1]) / (load - loads[i - 1]))
                return a + w * (b - a)
    except (IndexError, TypeError, ValueError):
        return None
    return None


def limit_utilisation(limit_kn: float, design_kn: float, factor: float) -> float:
    """Factored design load over the limit load: ``factor x design / limit``."""
    return (_v.positive("factor", factor) * _v.positive("design_kn", design_kn)
            / _v.positive("limit_kn", limit_kn))


def fraction_above(path, threshold: float) -> float:
    """Share of a path's length where the value is above ``threshold``, crossings interpolated.

    Accept a finite real threshold and at least two finite real rows of
    (position, ..., value). Positions must increase strictly. Interpolate
    linearly between samples.
    """
    threshold = _v.finite("threshold", threshold)
    data = _v.finite_values("path", path)
    if data.ndim != 2 or data.shape[1] < 2 or len(data) < 2:
        raise ValueError("path needs at least two finite rows of position and value")
    s, v = data[:, 0], data[:, -1] - threshold
    length = s[-1] - s[0]
    if np.any(np.diff(s) <= 0):
        raise ValueError("path positions must increase")
    above = 0.0
    for s0, s1, v0, v1 in zip(s, s[1:], v, v[1:]):
        if v0 > 0.0 and v1 > 0.0:
            above += s1 - s0
        elif v0 > 0.0 or v1 > 0.0:
            cross = s0 + (s1 - s0) * v0 / (v0 - v1)
            above += (cross - s0) if v0 > 0.0 else (s1 - cross)
    return float(above / length)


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


def spread_svg(bars: list[tuple[str, float, str]], title: str) -> str:
    """Horizontal bars of utilisation against 1.0: (label, value, group) with group "code" or "FEA".

    A code bar above 1.0 reads FAIL; an FEA bar shows its value alone (a comparison, no verdict)."""
    from digitalmodel.reporting.display import format_ratio

    left, width, row, top = 190.0, 330.0, 22.0, 30.0
    vmax = max(1.6, math.ceil(max(v for _, v, _ in bars) * 10.0 + 1.0) / 10.0)
    height = top + row * len(bars) + 34.0

    def x(v):
        return left + width * v / vmax

    parts = [f'<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 560 {height:.0f}" width="100%" role="img" '
             f'aria-labelledby="spread-title" font-family="Arial, sans-serif">',
             f'<title id="spread-title">{title}</title>']
    ticks = [i / 10.0 for i in range(0, int(round(vmax * 10)) + 1, 2)]
    for t in ticks:
        parts.append(f'<line x1="{x(t):.1f}" y1="{top - 4:.1f}" x2="{x(t):.1f}" y2="{top + row * len(bars):.1f}" '
                     'stroke="#dfe6ea" stroke-width="0.8"/>')
        parts.append(f'<text x="{x(t):.1f}" y="{top + row * len(bars) + 13:.1f}" font-size="10" fill="#4d6371" '
                     f'text-anchor="middle">{t:.1f}</text>')
    for i, (label, value, group) in enumerate(bars):
        y = top + row * i
        colour = _BLUE if group == "code" else _GREEN
        over = value > 1.0
        fail = over and group == "code"  # only a code formula carries a verdict; FEA bars are comparisons
        label_x = x(value) + 4 if over or x(value) + 40 < x(1.0) else x(1.0) + 4  # keep clear of the 1.0 line
        parts += [
            f'<text x="{left - 6:.1f}" y="{y + 14:.1f}" font-size="10.5" fill="{_INK}" text-anchor="end">{label}</text>',
            f'<rect x="{left:.1f}" y="{y + 4:.1f}" width="{x(value) - left:.1f}" height="{row - 8:.1f}" '
            f'fill="{colour}" fill-opacity="{0.95 if over else 0.6}"><title>{label}: {format_ratio(value)}</title></rect>',
            f'<text x="{label_x:.1f}" y="{y + 14:.1f}" font-size="10.5" fill="{_VERMILION if over else _INK}" '
            f'font-weight="{"bold" if over else "normal"}">{format_ratio(value)}{" FAIL" if fail else ""}</text>',
        ]
    parts += [f'<line x1="{x(1.0):.1f}" y1="{top - 8:.1f}" x2="{x(1.0):.1f}" y2="{top + row * len(bars):.1f}" '
              f'stroke="{_VERMILION}" stroke-width="1.6"/>',
              f'<text x="{x(1.0):.1f}" y="{top - 12:.1f}" font-size="10.5" fill="{_VERMILION}" '
              'text-anchor="middle">limit 1.0</text>',
              f'<text x="{left:.1f}" y="{top - 12:.1f}" font-size="10" fill="{_BLUE}">code formula</text>',
              f'<text x="{left + 80:.1f}" y="{top - 12:.1f}" font-size="10" fill="{_GREEN}">FEA</text>',
              f'<text x="{left + width / 2:.1f}" y="{height - 4:.1f}" font-size="10.5" fill="{_INK}" '
              'text-anchor="middle">utilisation</text>', "</svg>"]
    return "".join(parts)


def curve_svg(record: Mapping, limit: Mapping, marks: list[tuple[str, float]], factor: float) -> str:
    """Load against pin displacement of one elastic-plastic run, with the limit load and the design loads.

    ``marks`` are (label, design load kN); each is drawn on the curve, and its factored load
    (``factor`` x design) as a dotted line, so the 5.2.3 check reads off the picture.
    """
    from .report import fmt_number

    rows = record["curve"]
    u = [r[1] for r in rows]
    p = [r[0] for r in rows]
    umax = math.ceil(max(u))
    pmax = math.ceil(max([max(p)] + [factor * m for _, m in marks]) / 250.0) * 250.0
    left, right, top, bottom = 58.0, 520.0, 22.0, 262.0

    def x(v):
        return left + (right - left) * v / umax

    def y(v):
        return bottom - (bottom - top) * v / pmax

    parts = ['<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 560 300" width="100%" role="img" '
             'aria-labelledby="curve-title" font-family="Arial, sans-serif">',
             '<title id="curve-title">Load against pin displacement, elastic-plastic solve</title>']
    for t in range(0, int(pmax) + 1, 250):
        parts.append(f'<line x1="{left:.1f}" y1="{y(t):.1f}" x2="{right:.1f}" y2="{y(t):.1f}" stroke="#dfe6ea" '
                     'stroke-width="0.8"/>')
        parts.append(f'<text x="{left - 5:.1f}" y="{y(t) + 3.5:.1f}" font-size="10" fill="#4d6371" '
                     f'text-anchor="end">{t}</text>')
    for t in range(0, umax + 1):
        parts.append(f'<text x="{x(t):.1f}" y="{bottom + 14:.1f}" font-size="10" fill="#4d6371" '
                     f'text-anchor="middle">{t}</text>')
    parts.append(f'<path d="M {left:.1f} {top:.1f} L {left:.1f} {bottom:.1f} L {right:.1f} {bottom:.1f}" '
                 f'fill="none" stroke="{_INK}" stroke-width="1"/>')
    points = " ".join(f"{x(a):.1f},{y(b):.1f}" for a, b in zip(u, p))
    parts.append(f'<polyline points="{points}" fill="none" stroke="{_BLUE}" stroke-width="2"/>')
    if limit.get("limit_kn"):
        pl = limit["limit_kn"]
        parts += [f'<line x1="{left:.1f}" y1="{y(pl):.1f}" x2="{right:.1f}" y2="{y(pl):.1f}" stroke="{_VERMILION}" '
                  'stroke-width="1.4" stroke-dasharray="6 3"/>',
                  f'<text x="{right - 2:.1f}" y="{y(pl) - 5:.1f}" font-size="11" fill="{_VERMILION}" '
                  f'text-anchor="end" font-weight="bold">limit load {pl:.0f} kN</text>']
    for i, (label, load) in enumerate(marks):
        colour = (_GREEN, _PURPLE, _ORANGE)[i % 3]
        ud = at_load(record, load, "pin_uy_mm")
        if ud is not None:
            parts += [f'<circle cx="{x(ud):.1f}" cy="{y(load):.1f}" r="4" fill="{colour}"/>',
                      f'<text x="{x(ud) + 7:.1f}" y="{y(load) + 4:.1f}" font-size="10.5" fill="{colour}">'
                      f'{label} design load {fmt_number(load)} kN</text>']
        fl = factor * load
        # below its line, so it never meets the limit-load label above the limit line
        parts += [f'<line x1="{left:.1f}" y1="{y(fl):.1f}" x2="{right:.1f}" y2="{y(fl):.1f}" stroke="{colour}" '
                  'stroke-width="1.2" stroke-dasharray="2 3"/>',
                  f'<text x="{right - 2:.1f}" y="{y(fl) + 12:.1f}" font-size="10" fill="{colour}" text-anchor="end">'
                  f'{factor:g} x {label} load = {fl:.0f} kN</text>']
    parts += [f'<text x="{(left + right) / 2:.1f}" y="{bottom + 30:.1f}" font-size="10.5" fill="{_INK}" '
              'text-anchor="middle">pin-centre displacement (mm)</text>',
              f'<text x="14" y="{(top + bottom) / 2:.1f}" font-size="10.5" fill="{_INK}" text-anchor="middle" '
              f'transform="rotate(-90 14 {(top + bottom) / 2:.1f})">load on the padeye (kN)</text>', "</svg>"]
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
    limit_mpa = _v.positive("limit_mpa", limit_mpa)
    stresses = {(label, key): _v.non_negative(f"{name} {key}", run[name][key])
                for name, label in labels.items() for key in ("pm_mpa", "pm_pb_mpa")}
    parts = {f"{label} Pm": stresses[label, "pm_mpa"] / limit_mpa for label in labels.values()}
    parts.update({f"{label} Pm+Pb": stresses[label, "pm_pb_mpa"] / (1.5 * limit_mpa) for label in labels.values()})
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


def _plastic_runs(results: Mapping, fy: float) -> tuple[list[dict], dict | None, dict | None, dict]:
    """Select the mesh ladder and comparison runs for a positive yield stress.

    Each run needs positive mesh size, yield stress, solved load and pin travel,
    and a nonnegative tangent modulus. All must be finite real numbers.
    """
    fy = _v.positive("fy", fy)
    block = results["plastic"]
    runs = block["runs"]
    for r in runs:
        try:
            for field in ("element_mm", "yield_mpa", "load_kn", "pin_travel_mm"):
                _v.positive(field, r.get(field))
            _v.non_negative("tangent_mpa", r.get("tangent_mpa"))
        except TypeError as exc:
            raise ValueError(str(exc)) from exc
    ladder = sorted((r for r in runs if r["tangent_mpa"] == TANGENT_MPA and r["yield_mpa"] == fy),
                    key=lambda r: r["element_mm"], reverse=True)
    if not ladder:
        raise ValueError(f"limit load not established for case yield {fy:g} MPa")
    zero = next((r for r in runs if r["tangent_mpa"] == 0.0 and r["yield_mpa"] == fy), None)
    su = next((r for r in runs if r["yield_mpa"] == YIELD_15S_SU_MPA and r["tangent_mpa"] == TANGENT_MPA), None)
    return ladder, zero, su, block


def first_yield_kn(record: Mapping, yield_mpa: float) -> float | None:
    """Load at which the largest nodal von Mises first reaches yield (interpolated on the curve).

    ``None`` when no pair of curve rows brackets the yield: the curve stays below it, or its
    first row is already at or above it (#7108).
    """
    yield_mpa = _v.positive("yield_mpa", yield_mpa)
    rows = record["curve"]
    for a, b in zip(rows, rows[1:]):
        if a[4] < yield_mpa <= b[4]:
            return a[0] + (yield_mpa - a[4]) / (b[4] - a[4]) * (b[0] - a[0])
    return None


def _no_first_yield_text(record: Mapping, yield_mpa: float, design_kn: float) -> str:
    """Why ``first_yield_kn`` found no load: the curve stays below yield, or starts above it (#7108)."""
    rows = record["curve"]
    if rows and rows[0][4] >= yield_mpa:
        return (f"The largest nodal von Mises is already at or above the yield of {yield_mpa:g} MPa at the first "
                f"recorded load, {rows[0][0]:.0f} kN ({100 * rows[0][0] / design_kn:.0f} % of the N001 design "
                "load), so the load at first yield is below that and is not resolved by the curve.")
    peak = max((r[4] for r in rows), default=float("nan"))
    return (f"First yield at the hole is not established: the largest nodal von Mises on the curve, "
            f"{peak:.0f} MPa, stays below the yield of {yield_mpa:g} MPa.")


def report_parts(results: Mapping, result: Mapping, contour_png: bytes | None = None) -> dict:
    """Build padeye report sections from saved FE runs, code results and optional PNG bytes.

    Design and solved loads (kN), yield and allowable stresses (MPa) must be finite
    positive reals. Equivalent plastic strains must be finite nonnegative reals.
    If the saved reading is unusable, use the curve at the design load or
    leave the strain unestablished.
    """
    from dataclasses import replace

    from digitalmodel.common.limits import within_limit
    from digitalmodel.reporting.display import format_ratio as fr
    from digitalmodel.lifting_lug.code_checks import N001_BETA
    from .fea_capacity import FEA, PADEYE_ROWS, CapacityRow, FeaPreparation
    from .report import FeaDetail, Figure, fmt_number as fn

    if contour_png is not None and not isinstance(contour_png, bytes):
        raise TypeError("contour_png must be bytes when supplied")
    inputs = result["inputs"]
    fy = _v.positive("yield_strength_mpa", inputs["yield_strength_mpa"])
    codes = {r["code"]: r for r in result["codes"] if r["available"]}
    design = {c: _v.positive("design load", r["steps"]["design load"]["value"]) for c, r in codes.items()}
    stress_limit = {c: _v.positive("allowable stress", r["steps"]["allowable stress"]["value"])
                    for c, r in codes.items()}
    checks = _code_checks(result)
    contact = {c: _finest(results, c, "contact") for c in codes}
    cosine = _finest(results, N001_CODE, "cosine")
    n, d = N001_CODE, D273_CODE

    ladder, zero, su, block = _plastic_runs(results, fy)
    fine = ladder[-1]
    lim = limit_load(fine)
    pl = lim["limit_kn"]
    if pl is None:
        raise ValueError("the elastic-plastic curve is not flat: limit load not established")
    lim_su = limit_load(su) if su else {"limit_kn": None}
    pl_su = lim_su["limit_kn"]
    ladder_limits = [limit_load(r)["limit_kn"] for r in ladder]
    if len(ladder_limits) < 2 or None in ladder_limits:
        raise ValueError("mesh convergence not established for incomplete limit-load ladder")
    mesh_change = change(ladder_limits)[-1]
    refinement = f"{ladder[-2]['element_mm']:g} mm to {fine['element_mm']:g} mm"
    u523 = {c: limit_utilisation(pl, design[c], ASME_LOAD_FACTOR) for c in codes}
    u523_su = {c: limit_utilisation(pl_su, design[c], ASME_LOAD_FACTOR) for c in codes} if pl_su else {}
    factor = {c: fy / stress_limit[c] for c in codes}
    umat = {c: limit_utilisation(pl, design[c], factor[c]) for c in codes}

    def verdict(u):
        return "PASS" if within_limit(u, 1.0) else "FAIL"

    def solved_at(run, code):
        """True when ``run`` was solved at ``code``'s design load; its stresses then belong to that load."""
        return math.isclose(_v.positive("solved load_kn", run.get("load_kn")), design[code], rel_tol=1e-6)

    def load_phrase(run, code):
        if solved_at(run, code):
            return f"the {_SHORT[code]} load"
        return (f"the solved load {run['load_kn']:.1f} kN (not this case's {_SHORT[code]} design load "
                f"{design[code]:.1f} kN)")

    def withheld(run, code):
        return (f"not solved at this load: the saved deck was solved at {run['load_kn']:.1f} kN, this case's "
                f"{_SHORT[code]} design load is {design[code]:.1f} kN")

    def pct_text(x):
        return "under 0.01 %" if 100 * x < 0.01 else f"{100 * x:.2f} %"

    def code_governing(code):
        c = max(checks[code], key=lambda c: c["utilization"])
        return c["name"].replace("shear_tearout", "tear-out").replace("pin_bearing", "bearing")

    def plastic_evidence(run, limit):
        mesh = (f"ladder change {refinement} {pct_text(mesh_change)}" if run in ladder else
                f"mesh change not verified: only the {run['element_mm']:g} mm mesh was solved at yield "
                f"{fn(run['yield_mpa'])} MPa")
        return (f"{run['program']} batch MAPDL, {run['deck']} (SHA-256 {run['deck_sha256'][:16]}...), "
                f"{run['errors']} errors, solved {block['solved']}; mesh {run['element_mm']:g} mm, largest load "
                f"{limit['limit_kn']:.0f} kN, within {100 * limit['plateau_change']:.2f} % over the last "
                f"{limit['plateau_travel_mm']:.1f} mm of pin travel; {mesh}")

    def method_text(run, limit_kn, load, short):
        reading = (f"the {short} design load {fn(load)} kN is on the rising branch" if load <= limit_kn else
                   f"the {short} design load {fn(load)} kN is above this largest load: no reading at that load, "
                   "the ratio only")
        return (f"Elastic-plastic plane-stress FE (bilinear, yield {fn(run['yield_mpa'])} MPa, tangent modulus "
                f"{fn(run['tangent_mpa'])} MPa, small displacement), elastic pin, frictionless contact; pin driven "
                f"a further {run['pin_travel_mm']:g} mm and the load flattened; {reading}")

    conditional = ("Conditional comparison, no code verdict: this model's procedure (21 MPa tangent, own "
                   "stopping rule) is not shown equivalent to 5.2.3, and no allowable stress or load "
                   "combination for this lift is established")
    rows, util = [], {}
    for code, r in codes.items():
        short, load = _SHORT[code], design[code]
        rows.append(CapacityRow(
            FEA, f"Ratio in the ASME BPVC VIII-2 (2021) 5.2.3 format, not a 5.2.3 check; yield 1.5S = fy = "
                 f"{fy:g} MPa (case input)",
            method_text(fine, pl, load, short),
            f"U = 1.5 P / P_L with P_L the largest load on the curve. {conditional}",
            "digitalmodel.code_sensitivity.padeye_fea.apdl_deck (yield_mpa) and limit_load",
            value=u523[code], evidence=plastic_evidence(fine, lim), deck_sha256=fine["deck_sha256"]))
        if pl_su:
            rows.append(CapacityRow(
                FEA, f"Ratio in the ASME BPVC VIII-2 (2021) 5.2.3 format, not a 5.2.3 check; yield 1.5S = "
                     f"1.5 Su/2.4 = {fn(su['yield_mpa'])} MPa with the minimum Su {SU_MIN_MPA:g} MPa",
                method_text(su, pl_su, load, short),
                f"U = 1.5 P / P_L with P_L the largest load on the curve. {conditional}",
                "digitalmodel.code_sensitivity.padeye_fea.apdl_deck (yield_mpa) and limit_load",
                value=u523_su[code], evidence=plastic_evidence(su, lim_su)))
        rows.append(CapacityRow(
            FEA, f"Comparison reading, not a code method: the same limit load with the {short} material "
                 f"factor fy/S = {fn(factor[code])}",
            f"Largest load at fy = {fy:g} MPa; the code's own resistance factor in place of ASME's 1.5",
            "U = P x (fy/S) / P_L; no verdict is drawn", "digitalmodel.code_sensitivity.padeye_fea.limit_utilisation",
            value=umat[code], evidence=plastic_evidence(fine, lim)))
        run = contact[code]
        matches = solved_at(run, code)
        u = section_utilisation(run, stress_limit[code]) if matches else None
        linear_load = f"the {short} design load {fn(load)} kN" if matches else load_phrase(run, code)
        util[code] = u
        evidence = (f"{run['program']} batch MAPDL, {run['deck']} (SHA-256 {run['deck_sha256'][:16]}...), "
                    f"{run['errors']} errors, solved {results['solved']}; mesh {run['element_mm']:g} mm, "
                    f"change from previous mesh {100 * run['change']['tearout.pm_pb_mpa']:.2f} %")
        rows.append(CapacityRow(
            FEA, f"Elastic screen (r3), not a capacity: ASME VIII-2 5.2.2 format with S = {short} stress limit "
                 f"{fn(stress_limit[code])} MPa",
            f"Linear elastic plane-stress FE, elastic pin, frictionless contact, at {linear_load}; "
            "linearised on the tear-out line above the hole and the net section beside it",
            "Pm <= S; PL + Pb <= 1.5S (5.2.2); S is the code's stress limit, not an ASME II-D value",
            "digitalmodel.code_sensitivity.padeye_fea.apdl_deck and metrics",
            value=u and u["value"], evidence=evidence if u else "",
            status="" if u else withheld(run, code)))
        rows.append(CapacityRow(
            FEA, f"Screen only (not a code capacity): elastic peak von Mises / {short} stress limit",
            "Same linear model: largest nodal von Mises stress in the plate",
            "No limit: an elastic peak above yield marks local yielding, not failure",
            "digitalmodel.code_sensitivity.padeye_fea.metrics",
            value=run["peak_seqv_mpa"] / stress_limit[code] if u else None, evidence=evidence if u else "",
            status="" if u else withheld(run, code)))
    not_run = "not run; r4 solved an elastic-plastic limit-load comparison (not a 5.2.3 check)"
    for row in PADEYE_ROWS:
        if row.kind == FEA and ("5.2.2" in row.basis or "5.2.3" in row.basis or row.basis.startswith("Screen only")):
            continue
        rows.append(replace(row, status=row.status.replace("no solved FE model", not_run))
                    if row.kind == FEA else row)

    def cell_code(code, name):
        c = next(c for c in checks[code] if c["name"] == name)
        return f"{c['demand_mpa']:.0f} / {c['allowable_mpa']:.0f} MPa; U = {fr(c['utilization'])}"

    def cell_fea(code, kind):
        run, limit = contact[code], stress_limit[code]
        if not solved_at(run, code):
            return withheld(run, code)
        if kind == "bearing":
            return (f"peak contact {run['peak_contact_pressure_mpa']:.0f} MPa over "
                    f"\u00b1{run['contact_half_angle_deg']:.0f}\u00b0; p / limit = "
                    f"{run['peak_contact_pressure_mpa'] / limit:.2f}")
        if kind == "peak":
            return f"{run['peak_seqv_mpa']:.0f} MPa = {run['peak_seqv_mpa'] / fy:.2f} x yield (elastic)"
        line = run[kind]
        return (f"Pm {line['pm_mpa']:.0f}, Pm+Pb {line['pm_pb_mpa']:.0f} MPa; "
                f"Pm/S {fr(line['pm_mpa'] / limit)}, (Pm+Pb)/1.5S {fr(line['pm_pb_mpa'] / (1.5 * limit))}")

    def strain_at(run, code):
        saved = run.get("at_load")
        if solved_at(run, code) and isinstance(saved, Mapping):
            try:
                return _v.non_negative("max_epeq", saved.get("max_epeq"))
            except (TypeError, ValueError):
                pass  # The curve can still supply the missing force-step reading.
        return at_load(run, design[code], "max_epeq")

    strains = {
        code: [strain_at(run, code) if design[code] <= peak else None
               for run, peak in zip(ladder, ladder_limits)]
        for code in codes
    }

    def strain_grows(code):
        readings = strains[code]
        return (all(e is not None for e in readings)
                and all(a < b for a, b in zip(readings, readings[1:])))

    def cell_strain(code):
        if design[code] > pl:
            return "above the limit load"
        e = strains[code][-1]
        if e is None:
            return "plastic strain not established"
        trend = " (grows with mesh refinement)" if strain_grows(code) else ""
        return f"largest plastic strain {100 * e:.1f} % at the contact edge{trend}"

    def cell_capacity(code):
        return f"P at U = 1: {design[code] / codes[code]['value']:.0f} kN"

    def cell_limit(code):
        text = f"P_L {pl:.0f} kN (largest load on the curve); P_L / 1.5 = {pl / ASME_LOAD_FACTOR:.0f} kN"
        if pl_su:
            text += f" ({pl_su / ASME_LOAD_FACTOR:.0f} kN with Su {SU_MIN_MPA:g})"
        return text

    def cell_523(code):
        text = f"{fr(u523[code])}"
        if pl_su:
            text += f"; {fr(u523_su[code])} with Su {SU_MIN_MPA:g}"
        return text + " (no code verdict)"

    def screen_text(code):
        return fr(util[code]["value"]) if util[code] else withheld(contact[code], code)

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
        ("Plastic strain at the design load", "not checked by the code", cell_strain(n),
         "not checked by the code", cell_strain(d)),
        ("Capacity", cell_capacity(n), cell_limit(n), cell_capacity(d), cell_limit(d)),
        ("Utilisation, governing", f"{fr(codes[n]['value'])} {verdict(codes[n]['value'])} ({code_governing(n)})",
         f"1.5 P / P_L: {cell_523(n)}", f"{fr(codes[d]['value'])} {verdict(codes[d]['value'])} ({code_governing(d)})",
         f"1.5 P / P_L: {cell_523(d)}"),
        ("Utilisation, other FEA readings", "",
         f"code factor {fr(umat[n])}; 5.2.2 elastic screen {screen_text(n)}", "",
         f"code factor {fr(umat[d])}; 5.2.2 elastic screen {screen_text(d)}"),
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
                 if model == "contact" else "\u2014"),
                f"{100 * run['reaction_error']:.3f} %"))

    plastic_rows = [("Run", "Mesh (mm)", "Yield (MPa)", "Tangent (MPa)", "Elements", "Largest load (kN)",
                     "Spread, last 1 mm and peak", "Plastic strain at N001 load",
                     "Reaction error at N001 load" if all(solved_at(r, n) for r in ladder + [r for r in (zero, su) if r])
                     else "Reaction error at the solved load")]
    shown = ladder + [r for r in (zero, su) if r]

    def strain_text(e, limit_kn):
        if limit_kn is not None and design[n] > limit_kn:
            return "above the largest load"
        return "not established" if e is None else f"{100 * e:.1f} %"

    previous = None
    for i, run in enumerate(shown):
        lr = limit_load(run)
        strain = strains[n][i] if i < len(ladder) else strain_at(run, n)
        label = ("ladder" if run in ladder else "tangent 0 check" if run is zero else "1.5S = 1.5 Su/2.4")
        mesh = ""
        if run in ladder and previous:
            mesh = f" ({pct_text(abs(lr['limit_kn'] - previous) / lr['limit_kn'])})"
        if run in ladder:
            previous = lr["limit_kn"]
        elif run is su:
            mesh = " (one mesh only)"
        plastic_rows.append((label, f"{run['element_mm']:g}", fn(run["yield_mpa"]), fn(run["tangent_mpa"]),
                             f"{run['elements']}", f"{fn(lr['limit_kn'])}{mesh}" if lr["limit_kn"] else "not flat",
                             f"{100 * lr['plateau_change']:.2f} %", strain_text(strain, lr["limit_kn"]),
                             f"{100 * run['reaction_error']:.3f} %"))

    cn = contact[n]
    worst = max(abs(cn["change"][k]) for k in cn["change"] if cn["change"][k] is not None)
    t, dh, rr = inputs["plate_thickness_mm"], inputs["hole_diameter_mm"], inputs["outer_radius_mm"]
    nominal = 1000.0 * cn["load_kn"] / (2.0 * (rr - dh / 2.0) * t)
    fy_load = first_yield_kn(fine, fy)
    zero_lim = limit_load(zero)["limit_kn"] if zero else None
    su_ratio = (pl_su / pl) / (su["yield_mpa"] / fy) if pl_su else None
    lig = np.asarray(fine["ligament_at_end"])
    net = np.asarray(fine["net_at_end"])
    lig_points = int(np.sum(lig[:, 2] > 0.002))
    lig_share = fraction_above(lig, 0.002)
    net_max = float(np.nanmax(net[:, 2]))
    # U = 1 under proportional scaling of the largest load with 1.5S = 1.5 Su/2.4 (an estimate, not a solve)
    su_cap = 2.4 * fy / ASME_LOAD_FACTOR
    crossover = (
        "Scaling the largest load in proportion to 1.5S gives an estimated N001 ratio of 1 near "
        f"Su = {fn(su_cap * u523[n])} MPa."
        if u523[n] <= 1 else
        "The yield cap prevents the N001 ratio from reaching 1 by increasing Su alone."
    )
    strain_finding = "The N001 plastic strain trend is not established across the mesh refinements."
    if strain_grows(n):
        strain_finding = (
            "At the N001 load the largest plastic strain, at the edge of the pin contact, is "
            + ", ".join(f"{100 * e:.1f} %" for e in strains[n])
            + " on the " + ", ".join(format(r["element_mm"], "g") for r in ladder)
            + " mm meshes: it grows as the mesh is refined, so it is a contact-edge concentration, "
            "not a converged strain. The limit load does not depend on it. The codes do not check local strain."
        )
    pl_335 = pl * YIELD_50MM_MPA / fy
    headline = (
        f"FEA, conditional comparison (no code verdict): the elastic-plastic solve (MAPDL, "
        f"{fine['element_mm']:g} mm mesh, pin contact, yield {fy:g} MPa as the case input, tangent "
        f"{fine['tangent_mpa']:g} MPa) reaches a limit load of {pl:.0f} kN, the largest load on its curve, "
        f"{pl / design[n]:.2f} times the N001 design load and {pl / design[d]:.2f} times the 2.7-3 load; the "
        f"strain pattern suggests incipient shear-out of the head above the hole. The ratio 1.5 x design load / that load, in the ASME VIII-2 5.2.3 "
        f"format, is {fr(u523[n])} for N001 and {fr(u523[d])} for 2.7-3"
        + (f" ({fr(u523_su[n])} and {fr(u523_su[d])} with 1.5S = 1.5 Su/2.4, Su {SU_MIN_MPA:g} MPa)" if pl_su else "")
        + ". These are not 5.2.3 results: the tangent modulus, the stopping rule, the allowable stress and "
        f"the load combination are not shown to meet 5.2.3. The code formulas give {fr(codes[n]['value'])} "
        f"and {fr(codes[d]['value'])}. See page 2.")
    findings = (
        f"Largest load: the load-displacement curve rises to {pl:.0f} kN; every load over the last "
        f"{lim['plateau_travel_mm']:.1f} mm of pin travel is within {100 * lim['plateau_change']:.2f} % of it. "
        f"All {TRAVEL_SUBSTEPS} displacement substeps converged and the largest load is the last sample "
        f"({lim['pin_uy_mm']:.2f} mm), so the curve still rises very slightly and the solve did not reach "
        "nonconvergence: this is the model's own stopping rule, not the 5.2.3 limit load. The largest "
        f"load changes by {pct_text(mesh_change)} from {refinement}"
        + (f" and by {pct_text(abs(zero_lim - limit_load(ladder[-2])['limit_kn']) / zero_lim)} with a zero "
           "tangent modulus (2 mm), so the plateau is not hardening" if zero_lim else "") + ".",
        "Mechanism (a model interpretation of the strain field, not a code check and not a recorded "
        "collapse): at the end of the solve the plastic strain gathers in two bands that run from the hole "
        "flanks out to the edge of the head; the pattern is read as the head above the hole starting to shear "
        f"out between the bands as a plug. On the tear-out line itself {lig_points} of {len(lig)} sampled "
        f"points are past 0.2 % plastic strain, about {100 * lig_share:.0f} % of the length with the crossings "
        "interpolated (near the hole and at the outer edge). The largest sampled plastic strain on the net "
        f"section beside the hole is {100 * net_max:.2f} %. This matches the codes' tear-out (shear-out) mode, "
        "not net-section yield and not bending of the ligament, as an interpretation of this model.",
        (f"First yield at the hole comes at about {fy_load:.0f} kN, {100 * fy_load / design[n]:.0f} % of the N001 "
         f"design load. {strain_finding}"
         if fy_load else _no_first_yield_text(fine, fy, design[n])),
        f"Pin clearance concentrates the bearing: in the linear model contact covers about "
        f"\u00b1{cn['contact_half_angle_deg']:.0f}\u00b0 of the hole crown, not the \u00b190\u00b0 of a cosine "
        f"pressure, with a peak contact pressure of {cn['peak_contact_pressure_mpa']:.0f} MPa at {load_phrase(cn, n)}. "
        f"The N001 bearing formula gives "
        f"{next(c for c in checks[n] if c['name'] == 'pin_bearing')['demand_mpa']:.0f} MPa (it includes the "
        f"{inputs['padeye_use']} factor beta = {N001_BETA[inputs['padeye_use']]:.1f}) and 2.7-3 gives "
        f"{next(c for c in checks[d] if c['name'] == 'pin_bearing')['demand_mpa']:.0f} MPa at its design load.",
        f"2.7-3 {verdict(codes[d]['value'])}, governed by {code_governing(d)} "
        f"({fr(codes[d]['value'])} against 1.0). The separate FE ratio 1.5 P / P_L is {fr(u523[d])}.",
        f"The load model matters more than the mesh: a cosine pressure under-predicts the elastic tear-out Pm+Pb "
        f"by {100 * (1 - cosine['tearout']['pm_pb_mpa'] / cn['tearout']['pm_pb_mpa']):.0f} % and the peak by "
        f"{100 * (1 - cosine['peak_seqv_mpa'] / cn['peak_seqv_mpa']):.0f} % against the pin-contact model "
        f"(linear ladder; last refinement {100 * worst:.1f} % or less). The net-section membrane stress"
        f"{'' if solved_at(cn, n) else ' at ' + load_phrase(cn, n)}, {cn['net']['pm_mpa']:.0f} MPa, is {100 * abs(cn['net']['pm_mpa'] / nominal - 1):.1f} % from the hand "
        f"nominal P / (2 (R - D/2) t) = {nominal:.0f} MPa.",
    )
    limits = (
        f"No code verdict from the FEA. 5.2.3 asks for elastic-perfectly plastic material at 1.5S, small "
        f"displacement, and the load at nonconvergence. This model uses a tangent modulus of "
        f"{fine['tangent_mpa']:g} MPa (E/10000), NLGEOM off, and stops at a fixed pin travel; the largest load "
        "is the last converged sample. Its equivalence to 5.2.3, an allowable stress from an applicable code "
        "for this steel and the load combination for this lift are not established, so every FEA ratio is a "
        "conditional comparison. Local strain (5.3.3) and large-displacement collapse with a true "
        "stress-strain curve (5.2.4) are not run.",
        f"1.5S: ASME VIII-2 Class 2 takes S = min(Su/2.4, Sy/1.5) (assumed class; Class 1 uses Su/3.0 and "
        "is not considered). Su/2.4 governs below Su = 2.4 x fy / 1.5 = "
        f"{fn(su_cap)} MPa; at that Su the N001 ratio is already {fr(u523[n])}. {crossover} "
        "The tensile strength of the case steel is not established."
        + (f" At Su = {SU_MIN_MPA:g} MPa, 1.5S = {fn(YIELD_15S_SU_MPA)} MPa. "
           f"The two largest loads scale with the yield to {100 * abs(su_ratio - 1):.1f} %." if su_ratio else ""),
        f"Yield {fy:g} MPa is the case input. For comparison, EN 10025-2 gives S355 a minimum yield of "
        f"{YIELD_50MM_MPA:g} MPa for a 50 mm plate (40 to 63 mm). At that yield the proportional estimate "
        f"of the largest load is {fn(pl_335)} kN and the N001 ratio {fr(ASME_LOAD_FACTOR * design[n] / pl_335)}.",
        "Plane stress in 2D: no through-thickness variation, no pin bending, no out-of-plane load (3 % of "
        "the sling force in both codes), no cheek plates and no welds.",
        f"The fixed base {2 * rr:g} mm (2R) below the hole centre and the straight sides are modelling choices; "
        "the codes fix only the head. Frictionless contact, an elastic steel pin and a centred load are assumed.",
        ("Plastic strains at the contact edge are local and grow with mesh refinement; the limit load does not."
         if strain_grows(n) else "Plastic strain convergence at the N001 load is not established."),
        "The 5.2.2 elastic screen of r3 is kept for comparison; it is not a capacity, because the elastic peak "
        f"({cn['peak_seqv_mpa']:.0f} MPa) is above yield and the plate redistributes load.",
    )
    curve = Figure(
        f"Load against pin displacement, {fine['element_mm']:g} mm mesh: the curve flattens near its largest "
        f"load {pl:.0f} kN, the last sample. Dots: the design loads on the curve; dotted lines: 1.5 x each design "
        "load (the 5.2.3 load factor, for comparison only). Values in the table above.",
        svg=curve_svg(fine, lim, [("N001", design[n]), ("2.7-3", design[d])], ASME_LOAD_FACTOR),
        link="fea-plastic")
    figures = [curve]
    # The stress contour shows the force step of the finest plastic run.
    if contour_png and solved_at(fine, n):
        figures.append(Figure(
            f"Model diagnostic, not a code check. (a) von Mises at the N001 design load, elastic-plastic solve; "
            f"the white line bounds the yielded zone, drawn at {fn(fy - 1.0)} MPa, 1 MPa below the {fy:g} MPa "
            f"yield, so nodes at yield fall inside it; (b) plastic strain at the end of the solve. {fine['element_mm']:g} mm "
            "mesh, mirrored about the load axis; green: tear-out line above the hole; orange: net section "
            "beside it.",
            png=contour_png, link="fea-plastic"))
    bars = []
    for code in (n, d):
        short = _SHORT[code]
        bars.append((f"{short} code formula ({code_governing(code)})", codes[code]["value"], "code"))
        bars.append((f"{short} FEA 1.5 P / P_L, 1.5S = fy", u523[code], "FEA"))
        if pl_su:
            bars.append((f"{short} FEA 1.5 P / P_L, Su {SU_MIN_MPA:g} MPa", u523_su[code], "FEA"))
        bars.append((f"{short} FEA, code material factor", umat[code], "FEA"))
    chart = Figure(
        "Utilisation of each code and each FEA reading against 1.0, at that code's design load. Only the code "
        "bars carry a verdict. The FEA bars are conditional comparisons: 1.5 x design load over the largest "
        "load on the curve, and the same load with the code's own factor.",
        svg=spread_svg(bars, "Code spread and FEA utilisation against 1.0"), link="fea-comparison")
    curve_ends = ("the two 1 mm curves end at their largest load, so no step past their peak is recorded"
                  if su and su["element_mm"] == fine["element_mm"] == 1 and lim_su["end_kn"] == pl_su
                  and lim["end_kn"] == pl else "curve maxima are shown in the table")
    if zero:
        zc = zero["curve"]
        zi = max(range(len(zc)), key=lambda j: zc[j][0])
        if zi < len(zc) - 1:
            curve_ends += (f"; the {zero['element_mm']:g} mm zero-tangent check peaks at {fn(zc[zi][0])} kN at "
                           f"{zc[zi][1]:.2f} mm and ends {zc[-1][1] - zc[zi][1]:.2f} mm later "
                           f"{100 * (zc[zi][0] - zc[-1][0]) / zc[zi][0]:.2f} % lower, within the flatness test")
    contact_loads = ("each code's load" if all(solved_at(contact[c], c) for c in codes)
                     else f"the saved loads of {cn['load_kn']:.1f} and {contact[d]['load_kn']:.1f} kN")
    detail = FeaDetail(
        headline=headline,
        method=(f"Model: half of the padeye about the load axis, PLANE183 plane stress, t = {t:.3f} mm, "
                f"E = 210000 MPa, nu = 0.3, base fixed 2R below the hole centre. Pin: elastic steel disc of "
                f"diameter {inputs['pin_diameter_mm']:g} mm in the {dh:g} mm hole, frictionless contact "
                f"(CONTA172/TARGE169). Linear ladder (r3): 8, 4, 2, 1 mm, pin contact at {contact_loads} and a "
                "cosine pressure check. Elastic-plastic ladder (r4): 4, 2, 1 mm, bilinear plate (yield "
                f"{fy:g} MPa, tangent {fine['tangent_mpa']:g} MPa), pin elastic; {load_phrase(fine, n)} is applied by force, "
                f"then the pin is driven a further {fine['pin_travel_mm']:g} mm and the load flattens ("
                f"{curve_ends}). "
                f"Solved with {fine['program']} batch MAPDL on {results['solved']} (linear) and {block['solved']} "
                "(elastic-plastic)."),
        comparison=comparison,
        comparison_caption=(
            "Code cells: formula stress / code stress limit and the code's utilisation (bearing squared, "
            "as the code defines it). FEA cells: the linear 1 mm pin-contact model at the same code's design "
            "load (stresses, S = that code's stress limit), and the elastic-plastic 1 mm model (strain, largest "
            "load, ratios with no code verdict). Pm and Pm+Pb are von Mises values of the linearised stress "
            "(digitalmodel.solvers.calculix.stress_linearization)."),
        convergence=tuple(convergence),
        convergence_caption=(
            (f"Linear model, values at the N001 design load {fn(design[n])} kN" if solved_at(cn, n) else
             f"Linear model, values at the solved load {cn['load_kn']:.1f} kN, not this case's N001 design load "
             f"{design[n]:.1f} kN") + "; brackets: change from the previous "
            "(coarser) mesh. Reaction error: base reaction against the applied half load."),
        findings=findings, limits=limits,
        plastic=tuple(plastic_rows),
        plastic_caption=(
            "Largest load: the largest load on the curve, accepted when it and every load over the last 1 mm of "
            "pin travel lie within 0.5 % of each other. Brackets show change from the previous mesh. "
            "Single meshes do not establish convergence. Plastic strain is the largest nodal "
            "equivalent plastic strain in the plate at the N001 load."),
        plastic_figures=tuple(figures), spread_chart=chart, limits_title="Limits of the FE model")
    deck_path = Path(__file__).resolve().parents[3] / "docs/domains/lifting/padeye-fea" / fine["deck"]
    model = PadeyeFe(t, inputs["pin_diameter_mm"], dh, rr, fine["load_kn"], fine["element_mm"], "contact",
                     export_mesh=True, yield_mpa=fine["yield_mpa"], tangent_mpa=fine["tangent_mpa"],
                     pin_travel_mm=fine["pin_travel_mm"], travel_substeps=TRAVEL_SUBSTEPS)
    text = apdl_deck(model)
    if deck_path.is_file() and deck_path.read_text(encoding="ascii") != text:
        raise ValueError(f"{deck_path} differs from the deck this module writes")
    preparation = FeaPreparation(
        "digitalmodel.code_sensitivity.padeye_fea.apdl_deck", Path(fine["deck"]).name, text,
        (f"Geometry of the code checks: t = {t:.3f} mm, pin {inputs['pin_diameter_mm']:g} mm, hole {dh:g} mm, "
         f"R = {rr:g} mm, no cheek plates.",
         f"Plate bilinear: yield {fy:g} MPa, tangent modulus {fine['tangent_mpa']:g} MPa; pin elastic.",
         (f"Load: the N001 design load {design[n]:.1f} kN by force" if solved_at(fine, n) else
          f"Load: {fine['load_kn']:.1f} kN by force (not this case's N001 design load {design[n]:.1f} kN)")
         + ", in plane along the axis, through the pin "
         f"centre; then {fine['pin_travel_mm']:g} mm more pin displacement in {TRAVEL_SUBSTEPS} substeps.",
         "Base fixed 2R below the hole centre; this depth is a modelling choice, not a code input.",
         "The other decks (linear ladder, 4 and 2 mm, and comparison runs) are in "
         "docs/domains/lifting/padeye-fea/decks."))
    picture = Figure(
        "Padeye of the code checks, to scale: plate, hole, pin, N001 design load and the sections checked "
        "(bearing, tear-out) and the FEA-only net section. Values in the FEA comparison on page 2.",
        svg=sketch_svg(t, inputs["pin_diameter_mm"], dh, rr, design[n], "N001 design load"),
        link="fea-comparison")
    return {"fea": tuple(rows), "fea_detail": detail, "preparation": preparation, "picture": picture}


IMPROVEMENTS = (
    "Add the ASME VIII-2 5.2.4 elastic-plastic rung (true stress-strain curve of Annex 3-D, large "
    "displacement, load factor 2.4) and the 5.3.3 local strain check to the same deck generator.",
    "Hold the tensile strength of each steel beside its yield, so ASME S = min(Su/2.4, Sy/1.5) is computed "
    "and the 5.2.3 yield 1.5S is not a choice between two runs.",
    "Add a 3D solid padeye with cheek plates, welds and the out-of-plane load, so the checks both codes "
    "require and digitalmodel does not run (out-of-plane load, cheek welds, stress below the hole) get FE coverage.",
    "Run FE ladders through the ecosystem's licensed-run contract (fail-closed MAPDL runner with receipts) "
    "instead of a per-report script, and keep a CalculiX twin of each deck for a cross-solver check on "
    "machines without a licence.",
    "Implement ASME BTH-1 pinned connections, so the code-not-held row closes.",
    "Add a headless A4 print check to CI so page fit is tested on each change rather than by hand.",
)
