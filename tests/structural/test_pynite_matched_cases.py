"""PyNite matched cases for pilot P15: PyNite and digitalmodel on the same input.

Each case states a closed-form textbook value, the digitalmodel value and the
PyNite (PyNiteFEA, MIT) value of the same quantity. The closed form decides
which is right when the two codes differ. The module skips when PyNite is not
installed; PyNite is not a dependency of digitalmodel. Report:
``docs/oss-landscape/pynite-matched-cases-p15.md``.

Closed forms: AISC (1989), Manual of Steel Construction, ASD 9th ed., Beam
Diagrams and Formulas; Griffel (1970), Beam Formulas, cases 72-73; method of
joints and unit-load virtual work for the truss.

Sign convention of this module, which is that of
``structural_analysis.beam_cases``: deflection positive down, slope positive
clockwise (dv/dx with v down), moment sagging positive, reaction positive up,
applied couple clockwise positive. PyNite works in global Y up and
counterclockwise Mz, and reports a sagging ``Mz`` as negative on a member
along +X, so its deflections, rotations, moments and couples are negated.

Run ``python tests/structural/test_pynite_matched_cases.py`` to print the
comparison table used in the report.
"""

from __future__ import annotations

import tempfile
import warnings
from dataclasses import dataclass
from typing import Callable

import numpy as np
import pytest

pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")

from Pynite import FEModel3D  # noqa: E402

from digitalmodel.structural.beam_on_supports import (  # noqa: E402
    Strip,
    Support,
    solve_beam_on_supports,
)
from digitalmodel.structural.structural_analysis.beam_cases import (  # noqa: E402
    LineLoad,
    PointLoad,
    Span,
    beam_case,
    continuous_beam,
    portal_frame,
)

AXIAL_AREA = 1.0e9  # suppresses axial shortening, which the in-house models omit
OUT_OF_PLANE = 1.0e6  # Iy and J of a planar model; any positive value works
COMBO = "Combo 1"

# Beam data, consistent units (for example kN and m): span, EI, point load,
# uniform load, couple.
L, EI, P, W, M0 = 8.0, 20000.0, 16.0, 6.0, 40.0


@dataclass(frozen=True)
class Row:
    case: str
    quantity: str
    closed_form: float
    digitalmodel: float
    pynite: float

    def error(self, value: float) -> float:
        """Absolute difference of ``value`` from the closed form."""
        return abs(value - self.closed_form)


# --------------------------------------------------------------------------
# PyNite builders
# --------------------------------------------------------------------------


def _pynite_model(sections: dict[str, float], *, area: float = AXIAL_AREA):
    model = FEModel3D()
    model.add_material("unit", E=1.0, G=1.0, nu=0.3, rho=0.0)
    for name, ei in sections.items():
        model.add_section(name, A=area, Iy=OUT_OF_PLANE, Iz=ei, J=OUT_OF_PLANE)
    return model


def _in_plane(model, node: str, **fixed: bool) -> None:
    model.def_support(node, support_DZ=True, support_RX=True, support_RY=True, **fixed)


def _pynite_beam(support: str, load: str) -> dict[str, float]:
    """Two members with a midspan node C, so the midspan slope is a nodal RZ."""
    model = _pynite_model({"s": EI})
    for name, x in (("A", 0.0), ("C", L / 2), ("B", L)):
        model.add_node(name, x, 0, 0)
    model.add_member("M1", "A", "C", "unit", "s")
    model.add_member("M2", "C", "B", "unit", "s")
    left_fixed = support in ("fixed", "propped", "cantilever")
    _in_plane(model, "A", support_DX=True, support_DY=True, support_RZ=left_fixed)
    _in_plane(model, "C")
    if support == "cantilever":
        _in_plane(model, "B")
    else:
        _in_plane(model, "B", support_DY=True, support_RZ=support == "fixed")
    if load == "center":
        model.add_node_load("C", "FY", -P)
    elif load == "uniform":
        model.add_member_dist_load("M1", "FY", -W, -W)
        model.add_member_dist_load("M2", "FY", -W, -W)
    elif load == "couple":
        model.add_node_load("C", "MZ", -M0)
    elif load == "end_couple":
        model.add_node_load("B", "MZ", -M0)
    elif load == "tip":
        model.add_node_load("B", "FY", -P)
    model.analyze_linear()
    a, b, c = model.nodes["A"], model.nodes["B"], model.nodes["C"]
    return {
        "R left": a.RxnFY[COMBO],
        "R right": b.RxnFY[COMBO],
        "M left": -model.members["M1"].moment("Mz", 0.0),
        # Just right of C, as beam_cases.Beam.at() reports a coincident load.
        "M mid": -model.members["M2"].moment("Mz", 0.0),
        "v mid": -c.DY[COMBO],
        "v right": -b.DY[COMBO],
        "slope left": -a.RZ[COMBO],
        "slope mid": -c.RZ[COMBO],
        "slope right": -b.RZ[COMBO],
    }


def _ours_beam(support: str, load: str) -> dict[str, float]:
    magnitude = {"center": P, "uniform": W, "couple": M0, "end_couple": M0, "tip": P}
    beam = beam_case(f"{support}.{load}", L, EI, magnitude[load])
    mid = beam.at(L / 2)
    return {
        "R left": beam.reactions[0],
        "R right": beam.reactions[1],
        "M left": beam.end_moments[0],
        "M mid": mid.moment,
        "v mid": mid.deflection,
        "v right": beam.at(L).deflection,
        "slope left": beam.at(0).slope,
        "slope mid": mid.slope,
        "slope right": beam.at(L).slope,
    }


# --------------------------------------------------------------------------
# Closed forms (AISC 1989 Beam Diagrams and Formulas), this module's signs
# --------------------------------------------------------------------------

BEAM_CLOSED_FORMS: dict[str, dict[str, float]] = {
    # Case 7: simple span, central point load.
    "simple.center": {
        "R left": P / 2,
        "R right": P / 2,
        "M mid": P * L / 4,
        "v mid": P * L**3 / (48 * EI),
        "slope left": P * L**2 / (16 * EI),
        "slope right": -P * L**2 / (16 * EI),
    },
    # Case 1: simple span, uniform load.
    "simple.uniform": {
        "R left": W * L / 2,
        "R right": W * L / 2,
        "M mid": W * L**2 / 8,
        "v mid": 5 * W * L**4 / (384 * EI),
        "slope left": W * L**3 / (24 * EI),
        "slope right": -W * L**3 / (24 * EI),
    },
    # Simple span, clockwise couple at midspan: antisymmetric, no midspan
    # deflection; end slopes M0 L / (24 EI), anticlockwise.
    "simple.couple": {
        "R left": -M0 / L,
        "R right": M0 / L,
        "M mid": M0 / 2,  # just right of the couple
        "v mid": 0.0,
        "slope left": -M0 * L / (24 * EI),
        "slope right": -M0 * L / (24 * EI),
    },
    # Simple span, clockwise couple at the right end (hogging): near-end slope
    # M0 L / (3 EI), far-end M0 L / (6 EI), midspan rise M0 L^2 / (16 EI).
    "simple.end_couple": {
        "R left": -M0 / L,
        "R right": M0 / L,
        "M mid": -M0 / 2,
        "v mid": -M0 * L**2 / (16 * EI),
        "slope left": -M0 * L / (6 * EI),
        "slope right": M0 * L / (3 * EI),
    },
    # Case 16: fixed ends, central point load.
    "fixed.center": {
        "R left": P / 2,
        "R right": P / 2,
        "M left": -P * L / 8,
        "M mid": P * L / 8,
        "v mid": P * L**3 / (192 * EI),
        "slope left": 0.0,
        "slope right": 0.0,
    },
    # Case 15: fixed ends, uniform load.
    "fixed.uniform": {
        "R left": W * L / 2,
        "R right": W * L / 2,
        "M left": -W * L**2 / 12,
        "M mid": W * L**2 / 24,
        "v mid": W * L**4 / (384 * EI),
        "slope left": 0.0,
        "slope right": 0.0,
    },
    # Fixed ends, clockwise couple at midspan: end moments M0/4, reactions
    # 3 M0 / (2 L), midspan rotation M0 L / (16 EI) clockwise.
    "fixed.couple": {
        "R left": -3 * M0 / (2 * L),
        "R right": 3 * M0 / (2 * L),
        "M left": M0 / 4,
        "M mid": M0 / 2,
        "v mid": 0.0,
        "slope mid": M0 * L / (16 * EI),
    },
    # Case 24: cantilever, tip load.
    "cantilever.tip": {
        "R left": P,
        "M left": -P * L,
        "v right": P * L**3 / (3 * EI),
        "slope right": P * L**2 / (2 * EI),
    },
    # Case 22: cantilever, uniform load.
    "cantilever.uniform": {
        "R left": W * L,
        "M left": -W * L**2 / 2,
        "v right": W * L**4 / (8 * EI),
        "slope right": W * L**3 / (6 * EI),
    },
    # Cantilever, clockwise couple at the tip.
    "cantilever.end_couple": {
        "R left": 0.0,
        "M left": -M0,
        "v right": M0 * L**2 / (2 * EI),
        "slope right": M0 * L / EI,
    },
    # Case 12: fixed left, propped right, uniform load.
    "propped.uniform": {
        "R left": 5 * W * L / 8,
        "R right": 3 * W * L / 8,
        "M left": -W * L**2 / 8,
        "slope right": -W * L**3 / (48 * EI),
    },
    # Case 13: fixed left, propped right, central point load.
    "propped.center": {
        "R left": 11 * P / 16,
        "R right": 5 * P / 16,
        "M left": -3 * P * L / 16,
        "M mid": 5 * P * L / 32,
        "slope right": -P * L**2 / (32 * EI),
    },
}


def beam_rows(name: str) -> list[Row]:
    support, load = name.split(".")
    ours, theirs = _ours_beam(support, load), _pynite_beam(support, load)
    rows = []
    for quantity, expected in BEAM_CLOSED_FORMS[name].items():
        rows.append(Row(name, quantity, expected, ours[quantity], theirs[quantity]))
    return rows


# --------------------------------------------------------------------------
# Beam on point supports (structural.beam_on_supports) against PyNite
# --------------------------------------------------------------------------


def bos_simple_rows() -> list[Row]:
    result = solve_beam_on_supports(
        [Strip(0.0, L, -W * L)], [Support(0.0), Support(L)], ei=EI, n_elements=40
    )
    i = int(np.argmin(abs(result.x - L / 2)))
    theirs = _pynite_beam("simple", "uniform")
    return [
        Row(
            "supports.simple_uniform",
            "R left",
            W * L / 2,
            result.reactions[0],
            theirs["R left"],
        ),
        Row(
            "supports.simple_uniform",
            "R right",
            W * L / 2,
            result.reactions[1],
            theirs["R right"],
        ),
        # beam_on_supports reports displacement positive up.
        Row(
            "supports.simple_uniform",
            "v mid",
            5 * W * L**4 / (384 * EI),
            -result.w[i],
            theirs["v mid"],
        ),
        Row(
            "supports.simple_uniform",
            "M max",
            W * L**2 / 8,
            float(result.moment.max()),
            theirs["M mid"],
        ),
    ]


# Three-span beam of the scout pilot: spans 6/8/4, EI 12000/24000/12000,
# uniform 12 and 16 on the outer spans. Closed form: three-moment equation
# (Clapeyron 1857), M1 = -584/19, M2 = -158/19.
THREE_SPAN = ((6.0, 12000.0, 12.0), (8.0, 24000.0, 0.0), (4.0, 12000.0, 16.0))


def _pynite_three_span() -> dict[str, float]:
    model = _pynite_model({f"s{i}": ei for i, (_, ei, _) in enumerate(THREE_SPAN)})
    x = 0.0
    model.add_node("N0", 0, 0, 0)
    for i, (length, _, w) in enumerate(THREE_SPAN):
        x += length
        model.add_node(f"N{i + 1}", x, 0, 0)
        model.add_member(f"M{i}", f"N{i}", f"N{i + 1}", "unit", f"s{i}")
        if w:
            model.add_member_dist_load(f"M{i}", "FY", -w, -w)
    _in_plane(model, "N0", support_DX=True, support_DY=True)
    for i in range(1, 4):
        _in_plane(model, f"N{i}", support_DY=True)
    model.analyze_linear()
    middle = model.members["M1"]
    out = {f"R{i}": model.nodes[f"N{i}"].RxnFY[COMBO] for i in range(4)}
    out["M1"] = -middle.moment("Mz", 0.0)
    out["M2"] = -middle.moment("Mz", 8.0)
    return out


def three_span_rows() -> list[Row]:
    m1, m2 = -584 / 19, -158 / 19
    closed = {
        "M1": m1,
        "M2": m2,
        "R0": 36 + m1 / 6,
        "R1": 36 - m1 / 6 + (m2 - m1) / 8,
        "R2": (m1 - m2) / 8 + 32 - m2 / 4,
        "R3": 32 + m2 / 4,
    }
    theirs = _pynite_three_span()
    beam = continuous_beam(
        [Span(s, e, (LineLoad(0, s, w, w),) if w else ()) for s, e, w in THREE_SPAN]
    )
    ours_cb = {f"R{i}": r for i, r in enumerate(beam.reactions)}
    ours_cb["M1"], ours_cb["M2"] = beam.spans[1].end_moments
    bos = solve_beam_on_supports(
        [Strip(0.0, 6.0, -72.0), Strip(14.0, 18.0, -64.0)],
        [Support(0.0), Support(6.0), Support(14.0), Support(18.0)],
        ei=lambda x: 24000.0 if 6.0 < x < 14.0 else 12000.0,
        n_elements=180,
    )
    rows = [
        Row("continuous.three_span", k, v, ours_cb[k], theirs[k])
        for k, v in closed.items()
    ]
    rows += [
        Row(
            "supports.three_span",
            f"R{i}",
            closed[f"R{i}"],
            bos.reactions[i],
            theirs[f"R{i}"],
        )
        for i in range(4)
    ]
    return rows


# --------------------------------------------------------------------------
# In-house FE beam (structural.fe.von_mises_workflow) against PyNite
# --------------------------------------------------------------------------

E_STEEL, B_RECT, H_RECT = 2.0e11, 0.1, 0.2  # Pa, m, m
I_RECT, A_RECT = B_RECT * H_RECT**3 / 12, B_RECT * H_RECT
L_FE, P_FE, M_FE = 8.0, 16.0e3, 40.0e3  # m, N, N m


def _von_mises(fixed: list[int], loads: list[dict], n: int = 4) -> dict:
    from digitalmodel.structural.fe.von_mises_workflow import router

    settings = {
        "nodes": [{"id": i, "x": L_FE * i / n, "y": 0.0} for i in range(n + 1)],
        "elements": [
            {"id": i + 1, "node1": i, "node2": i + 1, "I": I_RECT, "A": A_RECT}
            for i in range(n)
        ],
        "boundary_conditions": {"fixed_nodes": fixed},
        "loads": loads,
        "material": {"E": E_STEEL, "nu": 0.3, "sigma_y": 355e6},
        "output_dir": tempfile.mkdtemp(),
    }
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        return router({"von_mises": settings})["von_mises"]


def _pynite_steel(fixed_right: bool, load: tuple[str, float, float]) -> dict:
    model = FEModel3D()
    model.add_material("steel", E=E_STEEL, G=E_STEEL / 2.6, nu=0.3, rho=0.0)
    model.add_section("rect", A=AXIAL_AREA, Iy=OUT_OF_PLANE, Iz=I_RECT, J=OUT_OF_PLANE)
    model.add_node("A", 0, 0, 0)
    model.add_node("B", L_FE, 0, 0)
    model.add_member("M", "A", "B", "steel", "rect")
    model.def_support("A", *[True] * 6)
    if fixed_right:
        model.def_support("B", *[True] * 6)
    else:
        _in_plane(model, "B")
    model.add_member_pt_load("M", *load)
    model.analyze_linear()
    member = model.members["M"]
    return {
        "w right": model.nodes["B"].DY[COMBO],
        "w mid": member.deflection("dy", L_FE / 2),
        "max |M|": max(abs(member.max_moment("Mz")), abs(member.min_moment("Mz"))),
    }


def von_mises_rows() -> list[Row]:
    c = H_RECT / 2
    ei = E_STEEL * I_RECT
    rows = []
    # Cantilever, downward tip load. Displacement positive up (global y).
    out = _von_mises([0], [{"node": 4, "direction": "y", "magnitude": -P_FE}])
    pn = _pynite_steel(False, ("FY", -P_FE, L_FE))
    rows += [
        Row(
            "fe.cantilever_tip",
            "w right (m)",
            -P_FE * L_FE**3 / (3 * ei),
            -out["max_displacement"],
            pn["w right"],
        ),
        Row(
            "fe.cantilever_tip",
            "max stress (Pa)",
            P_FE * L_FE * c / I_RECT,
            out["max_stress"],
            pn["max |M|"] * c / I_RECT,
        ),
    ]
    # Fixed-fixed, central point load.
    out = _von_mises([0, 4], [{"node": 2, "direction": "y", "magnitude": -P_FE}])
    pn = _pynite_steel(True, ("FY", -P_FE, L_FE / 2))
    rows += [
        Row(
            "fe.fixed_center",
            "w mid (m)",
            -P_FE * L_FE**3 / (192 * ei),
            -out["max_displacement"],
            pn["w mid"],
        ),
        Row(
            "fe.fixed_center",
            "max stress (Pa)",
            P_FE * L_FE / 8 * c / I_RECT,
            out["max_stress"],
            pn["max |M|"] * c / I_RECT,
        ),
    ]
    # Cantilever, anticlockwise tip moment: tip rises M L^2 / (2 EI).
    out = _von_mises([0], [{"node": 4, "direction": "moment", "magnitude": M_FE}])
    pn = _pynite_steel(False, ("Mz", M_FE, L_FE))
    rows += [
        Row(
            "fe.cantilever_moment",
            "w right (m)",
            M_FE * L_FE**2 / (2 * ei),
            out["max_displacement"],
            pn["w right"],
        ),
        Row(
            "fe.cantilever_moment",
            "max stress (Pa)",
            M_FE * c / I_RECT,
            out["max_stress"],
            pn["max |M|"] * c / I_RECT,
        ),
    ]
    return rows


# --------------------------------------------------------------------------
# Pinned portal frames (beam_cases.portal_frame) against PyNite
# --------------------------------------------------------------------------

SPAN, HEIGHT, EI_BEAM, EI_COL = 12.0, 6.0, 36000.0, 18000.0


def _pynite_portal(load: Callable) -> dict[str, float]:
    model = _pynite_model({"beam": EI_BEAM, "column": EI_COL})
    for name, x, y in (
        ("A", 0, 0),
        ("B", 0, HEIGHT),
        ("C", SPAN, HEIGHT),
        ("D", SPAN, 0),
    ):
        model.add_node(name, x, y, 0)
    model.add_member("colL", "A", "B", "unit", "column")
    model.add_member("beam", "B", "C", "unit", "beam")
    model.add_member("colR", "D", "C", "unit", "column")
    for name in "ABCD":
        fixed = {"support_DX": True, "support_DY": True} if name in "AD" else {}
        _in_plane(model, name, **fixed)
    load(model)
    model.analyze_linear()
    beam = model.members["beam"]
    return {
        "thrust H": model.nodes["A"].RxnFX[COMBO],
        "R left": model.nodes["A"].RxnFY[COMBO],
        "knee M left": -beam.moment("Mz", 0.0),
        "knee M right": -beam.moment("Mz", SPAN),
        "beam v at load": -beam.deflection("dy", 3.0),
        "beam M at load": -beam.moment("Mz", 3.0),
        "knee sway": model.nodes["B"].DX[COMBO],
        "knee sway right": model.nodes["C"].DX[COMBO],
        "column sway z=3": -model.members["colL"].deflection("dy", 3.0),
    }


def portal_rows() -> list[Row]:
    rows = []
    # Griffel case 73, uniform load 6 on the beam (the scout pilot's case).
    w = 6.0
    frame = portal_frame(
        Span(SPAN, EI_BEAM, (LineLoad(0, SPAN, w, w),)), HEIGHT, EI_COL
    )
    theirs = _pynite_portal(lambda m: m.add_member_dist_load("beam", "FY", -w, -w))
    k = (EI_BEAM / EI_COL) * (HEIGHT / SPAN)
    h_cf = w * SPAN**2 / (4 * HEIGHT * (2 * k + 3))
    rows += [
        Row("portal.uniform", "thrust H", h_cf, frame.horizontal, theirs["thrust H"]),
        Row(
            "portal.uniform",
            "knee M left",
            -h_cf * HEIGHT,
            frame.beam.end_moments[0],
            theirs["knee M left"],
        ),
        Row(
            "portal.uniform",
            "column sway z=3",
            -0.0054,
            frame.column(3).deflection,
            theirs["column sway z=3"],
        ),
    ]
    # Point load at the quarter span: asymmetric, so the frame sways.
    # Griffel case 72 (concentrated load): H = 3 P a b / (2 h L (2k + 3)).
    p, a = 24.0, 3.0
    b = SPAN - a
    frame = portal_frame(Span(SPAN, EI_BEAM, (PointLoad(a, p),)), HEIGHT, EI_COL)
    theirs = _pynite_portal(lambda m: m.add_member_pt_load("beam", "FY", -p, a))
    h_cf = 3 * p * a * b / (2 * HEIGHT * SPAN * (2 * k + 3))
    rows += [
        Row(
            "portal.quarter_point",
            "thrust H",
            h_cf,
            frame.horizontal,
            theirs["thrust H"],
        ),
        Row(
            "portal.quarter_point",
            "R left",
            p * b / SPAN,
            frame.beam.reactions[0],
            theirs["R left"],
        ),
        Row(
            "portal.quarter_point",
            "knee M left",
            -h_cf * HEIGHT,
            frame.beam.end_moments[0],
            theirs["knee M left"],
        ),
        Row(
            "portal.quarter_point",
            "knee M right",
            -h_cf * HEIGHT,
            frame.beam.end_moments[1],
            theirs["knee M right"],
        ),
        Row(
            "portal.quarter_point",
            "beam M at load",
            p * a * b / SPAN - h_cf * HEIGHT,
            frame.beam.at(a).moment,
            theirs["beam M at load"],
        ),
        # Sway = (theta_A0 - theta_B0) h / 2 = P a b (b - a) h / (12 EI L), rightward.
        Row(
            "portal.quarter_point",
            "knee sway (left column)",
            p * a * b * (b - a) * HEIGHT / (12 * EI_BEAM * SPAN),
            frame.column(HEIGHT).deflection,
            theirs["knee sway"],
        ),
        Row(
            "portal.quarter_point",
            "knee sway (right column)",
            p * a * b * (b - a) * HEIGHT / (12 * EI_BEAM * SPAN),
            frame.column(HEIGHT, right=True).deflection,
            theirs["knee sway right"],
        ),
    ]
    return rows


# --------------------------------------------------------------------------
# Square plate (plate_capacity.elastic_bending) against PyNite MITC4
# --------------------------------------------------------------------------


def plate_rows(divisions: int = 8) -> list[Row]:
    from digitalmodel.fea.mesh_machine.schema import PlateCase
    from digitalmodel.structural.plate_capacity.elastic_bending import square_bending

    a, t, e, nu, q = 1000.0, 10.0, 200000.0, 0.3, 0.01
    case = PlateCase(
        length={"value": a, "unit": "mm"},
        width={"value": a, "unit": "mm"},
        design_thickness={"value": t, "unit": "mm"},
        youngs_modulus={"value": e, "unit": "MPa"},
        poissons_ratio=nu,
        support="simply_supported",
        pressure={"value": q, "unit": "MPa"},
    )
    ours = square_bending(case).w_mm
    model = FEModel3D()
    model.add_material("steel", e, e / (2 * (1 + nu)), nu, 0.0)
    model.add_rectangle_mesh(
        "P", a / divisions, a, a, t, "steel", plane="XY", element_type="Quad"
    )
    model.meshes["P"].generate()
    for name, node in model.nodes.items():
        if min(node.X, a - node.X, node.Y, a - node.Y) < 1e-6:
            model.def_support(name, True, True, True, False, False, False)
    for name in model.quads:
        model.add_quad_surface_pressure(name, q)
    model.analyze_linear(check_stability=False)
    centre = min(
        model.nodes.values(), key=lambda n: (n.X - a / 2) ** 2 + (n.Y - a / 2) ** 2
    )
    # Navier double series, 0.0040624 q a^4 / D (Timoshenko and
    # Woinowsky-Krieger 1959, Table 8); the in-house function rounds it to 0.00406.
    rigidity = e * t**3 / (12 * (1 - nu**2))
    return [
        Row(
            "plate.square_ss",
            "w centre (mm)",
            0.0040624 * q * a**4 / rigidity,
            ours,
            abs(centre.DZ[COMBO]),
        )
    ]


# --------------------------------------------------------------------------
# Cases with no digitalmodel equivalent: PyNite against closed form only
# --------------------------------------------------------------------------


def pynite_truss() -> dict[str, float]:
    """Three-bar truss: A(0,0) pinned, B(8,0) roller, C(4,3), 10 down at C.

    Method of joints: AC = BC = -25/3 (compression), AB = +20/3.
    Unit-load virtual work: v_C = sum(N n L / EA) = 105 / EA, EA = 1e5.
    """
    ea = 1.0e5
    model = FEModel3D()
    model.add_material("unit", E=1.0, G=1.0, nu=0.3, rho=0.0)
    model.add_section("bar", A=ea, Iy=1.0, Iz=1.0, J=1.0)
    for name, x, y in (("A", 0, 0), ("B", 8, 0), ("C", 4, 3)):
        model.add_node(name, x, y, 0)
    for name, i, j in (("AB", "A", "B"), ("AC", "A", "C"), ("BC", "B", "C")):
        model.add_member(name, i, j, "unit", "bar")
        model.def_releases(name, Ryi=True, Rzi=True, Ryj=True, Rzj=True)
    # Every member end is released in bending, so joint rotations carry no
    # stiffness; they are held to keep the matrix regular and transmit nothing.
    model.def_support("A", True, True, True, True, True, True)
    model.def_support("B", False, True, True, True, True, True)
    model.def_support("C", False, False, True, True, True, True)
    model.add_node_load("C", "FY", -10.0)
    model.analyze_linear(check_stability=False)
    return {
        "N AB": model.members["AB"].axial(4.0),
        "N AC": model.members["AC"].axial(2.5),
        "v C": -model.nodes["C"].DY[COMBO],
    }


def pynite_inclined_cantilever() -> float:
    """Cantilever from (0,0) to (4,3), L = 5, vertical tip load P = 10.

    Vertical tip deflection = P L^3 cos^2 a / (3 EI) + P L sin^2 a / EA.
    """
    model = _pynite_model({"s": 2000.0}, area=1.0e4)
    model.add_node("A", 0, 0, 0)
    model.add_node("B", 4, 3, 0)
    model.add_member("M", "A", "B", "unit", "s")
    model.def_support("A", *[True] * 6)
    _in_plane(model, "B")
    model.add_node_load("B", "FY", -10.0)
    model.analyze_linear()
    return -model.nodes["B"].DY[COMBO]


# --------------------------------------------------------------------------
# Tests
# --------------------------------------------------------------------------

REL = 1e-6


def _check(rows: list[Row], rel: float = REL, abs_floor: float = 1e-12) -> None:
    for row in rows:
        scale = max(abs(row.closed_form), abs_floor)
        tol = rel * scale + abs_floor
        assert row.error(row.digitalmodel) <= tol, f"digitalmodel off: {row}"
        assert row.error(row.pynite) <= tol, f"PyNite off: {row}"


@pytest.mark.parametrize("name", sorted(BEAM_CLOSED_FORMS))
def test_beam_cases_match_closed_form_and_pynite(name):
    _check(beam_rows(name), abs_floor=1e-9)


def test_end_couple_moment_convention_is_documented_not_an_error():
    # beam_cases reports end_moments before applied end couples (its Beam
    # docstring); PyNite reports the internal moment at the end, which
    # includes the couple. Both are right under their own definitions.
    ours = beam_case("simple.end_couple", L, EI, M0)
    assert ours.end_moments[1] == 0.0
    assert _pynite_beam("simple", "end_couple")["M left"] == pytest.approx(
        0.0, abs=1e-9
    )
    model_moment = -_pynite_beam_end_moment_right()
    assert model_moment == pytest.approx(-M0)


def _pynite_beam_end_moment_right() -> float:
    model = _pynite_model({"s": EI})
    model.add_node("A", 0, 0, 0)
    model.add_node("B", L, 0, 0)
    model.add_member("M", "A", "B", "unit", "s")
    _in_plane(model, "A", support_DX=True, support_DY=True)
    _in_plane(model, "B", support_DY=True)
    model.add_member_pt_load("M", "Mz", -M0, L)
    model.analyze_linear()
    return model.members["M"].moment("Mz", L)


def test_beam_on_supports_matches_closed_form_and_pynite():
    _check(bos_simple_rows(), rel=1e-8)


def test_three_span_matches_three_moment_equation_and_pynite():
    # beam_on_supports discretises EI and loads per element: 1e-8 relative.
    _check(three_span_rows(), rel=1e-8)


def test_in_house_fe_beam_matches_closed_form_and_pynite():
    _check(von_mises_rows(), rel=1e-8)


def test_portal_frames_match_griffel_and_pynite():
    # PyNite residual comes from the finite axial area (1e9).
    _check(portal_rows(), rel=1e-4)


def test_square_plate_matches_navier_and_pynite_mitc4():
    # The in-house coefficient is rounded to 0.00406; MITC4 at 8 x 8 is
    # within 0.2 % of the series value.
    _check(plate_rows(8), rel=3e-3)


def test_truss_has_no_in_house_equivalent_pynite_matches_joints():
    out = pynite_truss()
    assert out["N AB"] == pytest.approx(-20 / 3, rel=1e-6)  # PyNite: tension negative
    assert out["N AC"] == pytest.approx(25 / 3, rel=1e-6)
    assert out["v C"] == pytest.approx(105 / 1.0e5, rel=1e-6)


def test_inclined_member_refused_in_house_pynite_matches_closed_form():
    from digitalmodel.structural.fe.model_builder import _require_along_x

    with pytest.raises(ValueError, match="must run along"):
        _require_along_x(1, np.array([0.0, 0.0]), np.array([4.0, 3.0]), "w")
    expected = 10 * 125 * 0.64 / (3 * 2000.0) + 10 * 5 * 0.36 / 1.0e4
    assert pynite_inclined_cantilever() == pytest.approx(expected, rel=1e-9)


# Unusual inputs ------------------------------------------------------------


def test_zero_length_refused_by_both():
    with pytest.raises(ValueError, match="finite and positive"):
        beam_case("simple.center", 0.0, EI, P)
    with pytest.raises(ValueError, match="x_end > x_start"):
        Strip(0.0, 0.0, -1.0)
    model = _pynite_model({"s": EI})
    model.add_node("A", 0, 0, 0)
    model.add_node("B", 0, 0, 0)
    model.add_member("M", "A", "B", "unit", "s")  # accepted at build time
    model.def_support("A", *[True] * 6)
    model.add_node_load("B", "FY", -1.0)
    with pytest.raises(Exception, match="Unstable"):
        model.analyze_linear()


def test_zero_load_gives_zero_in_both():
    ours = beam_case("cantilever.tip", L, EI, 0.0)
    assert ours.at(L).deflection == 0.0 and ours.reactions == (0.0, 0.0)
    bos = solve_beam_on_supports(
        [Strip(0.0, L, 0.0)], [Support(0.0), Support(L)], ei=EI
    )
    assert bos.reactions == pytest.approx([0.0, 0.0], abs=1e-15)
    out = _von_mises([0], [{"node": 4, "direction": "y", "magnitude": 0.0}])
    assert out["max_displacement"] == 0.0 and out["max_stress"] == 0.0
    model = _pynite_model({"s": EI})
    model.add_node("A", 0, 0, 0)
    model.add_node("B", L, 0, 0)
    model.add_member("M", "A", "B", "unit", "s")
    model.def_support("A", *[True] * 6)
    _in_plane(model, "B")
    model.analyze_linear()  # no load at all
    assert model.nodes["B"].DY[COMBO] == 0.0


def _int_cantilever(cast) -> dict[str, float]:
    """Cantilever in N and mm with every input given as ``cast``.

    E = 200000 MPa, G = 77000 MPa, Iz = 2e9 mm^4, J = 1e6 mm^4, L = 8000 mm,
    tip load 16000 N down and tip torque 1e6 N mm. E Iz and G J exceed the
    int32 range (2**31 - 1).
    """
    model = FEModel3D()
    model.add_material("u", E=cast(200000), G=cast(77000), nu=0.3, rho=0.0)
    model.add_section(
        "s", A=cast(10000), Iy=cast(10**6), Iz=cast(2_000_000_000), J=cast(10**6)
    )
    model.add_node("A", cast(0), cast(0), cast(0))
    model.add_node("B", cast(8000), cast(0), cast(0))
    model.add_member("M", "A", "B", "u", "s")
    model.def_support("A", *[True] * 6)
    model.add_member_pt_load("M", "FY", cast(-16000), cast(8000))
    model.add_member_pt_load("M", "Mx", cast(1_000_000), cast(8000))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", RuntimeWarning)
        model.analyze_linear()
        return {
            "v mid": -model.members["M"].deflection("dy", 4000.0),
            "twist": model.nodes["B"].RX[COMBO],
        }


INT_CLOSED_FORM = {
    "v mid": 16000 * 4000.0**2 * (3 * 8000 - 4000) / (6 * 200000 * 2e9),  # 2.1333 mm
    "twist": 1e6 * 8000 / (77000 * 1e6),  # 0.10390 rad
}


@pytest.mark.parametrize("cast", [np.int64, float])
def test_numpy_int64_inputs_match_in_both(cast):
    ours = beam_case(
        "cantilever.tip", cast(8000), cast(2_000_000_000) * 200000, cast(16000)
    )
    assert ours.at(4000).deflection == pytest.approx(INT_CLOSED_FORM["v mid"])
    theirs = _int_cantilever(cast)
    for key, value in INT_CLOSED_FORM.items():
        assert theirs[key] == pytest.approx(value, rel=1e-9)


def test_numpy_int32_inputs_digitalmodel_right_pynite_overflows():
    # digitalmodel casts span, EI and loads to float (beam_cases.Span).
    ours = beam_case(
        "simple.center", np.int32(8000), np.int32(2_000_000_000), np.int32(16)
    )
    assert ours.at(4000).deflection == pytest.approx(16 * 8000.0**3 / (48 * 2e9))
    bos = solve_beam_on_supports(
        [Strip(np.int32(0), np.int32(8000), np.int32(-48000))],
        [Support(np.int32(0)), Support(np.int32(8000))],
        ei=np.int32(2_000_000_000),
        n_elements=40,
    )
    assert -bos.w.min() == pytest.approx(5 * 6 * 8000.0**4 / (384 * 2e9), rel=1e-9)
    # PyNite multiplies the inputs in their own dtype: G J = 7.7e10 wraps in
    # int32, so the tip twist is wrong in sign and magnitude, with only a
    # RuntimeWarning. An adapter must cast inputs to float.
    theirs = _int_cantilever(np.int32)
    assert theirs["twist"] != pytest.approx(INT_CLOSED_FORM["twist"], rel=0.5)


# --------------------------------------------------------------------------
# Table for the report
# --------------------------------------------------------------------------


def all_rows() -> list[Row]:
    rows = []
    for name in BEAM_CLOSED_FORMS:
        rows += beam_rows(name)
    return (
        rows
        + bos_simple_rows()
        + three_span_rows()
        + von_mises_rows()
        + portal_rows()
        + plate_rows(8)
    )


def main() -> None:
    from importlib.metadata import version

    print(f"PyNiteFEA {version('PyNiteFEA')}, numpy {np.__version__}")
    print(
        "| case | quantity | closed form | digitalmodel | PyNite | max rel. diff to closed form |"
    )
    print("|---|---|---:|---:|---:|---:|")
    for r in all_rows():
        scale = max(abs(r.closed_form), 1e-12)
        worst = max(r.error(r.digitalmodel), r.error(r.pynite)) / scale
        shown = (
            f"{worst:.1e}"
            if abs(r.closed_form) > 1e-12
            else f"abs {max(r.error(r.digitalmodel), r.error(r.pynite)):.0e}"
        )
        print(
            f"| {r.case} | {r.quantity} | {r.closed_form:.6g} | {r.digitalmodel:.6g} | {r.pynite:.6g} | {shown} |"
        )
    print()
    print(
        "truss",
        pynite_truss(),
        "closed form N AB 6.667 (T), N AC -8.333 (C), v C 1.05e-3",
    )
    print("inclined", pynite_inclined_cantilever())
    for cast in (np.int64, np.int32):
        print(cast.__name__, _int_cantilever(cast), "closed form", INT_CLOSED_FORM)


if __name__ == "__main__":
    main()
