"""PyNite matched cases for pilot P15: PyNite and digitalmodel on the same input.

Each case states a closed-form textbook value, the digitalmodel value and the
PyNite (PyNiteFEA, MIT) value of the same quantity. The closed form decides
which is right when the two codes differ. The module skips when PyNite is not
installed. The pynite extra pins PyNiteFEA 2.0.2. Report:
``docs/oss-landscape/pynite-matched-cases-p15.md``.

Closed forms are written out below and stand on their own: standard
Euler-Bernoulli beam formulas, the three-moment equation, the pinned-portal
thrust formulas that ``beam_cases.portal_frame`` cites as Griffel (1970),
Beam Formulas, cases 72-73 (not checked here against the printed book), the
Navier series for the plate, and method of joints with unit-load virtual work
for the truss.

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

import math
import sys
import tempfile
import warnings
from dataclasses import dataclass
from pathlib import Path
from typing import Callable
from unittest import mock

import numpy as np
import pytest

pytest.importorskip("Pynite", reason="optional PyNiteFEA is not installed")

from Pynite import FEModel3D  # noqa: E402

if __name__ == "__main__" and not __package__:
    # Running this file directly puts only tests/structural on the import path.
    sys.path.insert(0, str(Path(__file__).resolve().parents[2]))

from digitalmodel.common.validate import finite, in_range, positive  # noqa: E402
from tests.structural.test_pynite_int32_arithmetic import (  # noqa: E402
    INT_CLOSED_FORM,
    INT_E,
    INT_G,
    INT_IZ,
    INT_J,
    INT_L,
    INT_P,
    INT_T,
    INT_X,
    assert_int32_overflow_signature,
    int32_overflow_repro,
    int_promotion_bits,
)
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
        return abs(finite("value", value) - finite("closed_form", self.closed_form))


# --------------------------------------------------------------------------
# PyNite builders
# --------------------------------------------------------------------------


def _pynite_model(sections: dict[str, float], *, area: float = AXIAL_AREA):
    if not sections:
        raise ValueError("a section is required")
    area = positive("area", area)
    model = FEModel3D()
    model.add_material("unit", E=1.0, G=1.0, nu=0.3, rho=0.0)
    for name, ei in sections.items():
        model.add_section(
            name, A=area, Iy=OUT_OF_PLANE, Iz=positive("EI", ei), J=OUT_OF_PLANE
        )
    return model


def _in_plane(model, node: str, **fixed: bool) -> None:
    if any(not isinstance(flag, bool) for flag in fixed.values()):
        raise TypeError("restraints must be boolean")
    model.def_support(node, support_DZ=True, support_RX=True, support_RY=True, **fixed)


def _pynite_beam(support: str, load: str) -> dict[str, float]:
    """Two members with a midspan node C, so the midspan slope is a nodal RZ."""
    if f"{support}.{load}" not in BEAM_CLOSED_FORMS:
        raise ValueError("unknown beam support or load")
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
# Closed forms, written out; this module's signs
# --------------------------------------------------------------------------

BEAM_CLOSED_FORMS: dict[str, dict[str, float]] = {
    # Simple span, central point load.
    "simple.center": {
        "R left": P / 2,
        "R right": P / 2,
        "M mid": P * L / 4,
        "v mid": P * L**3 / (48 * EI),
        "slope left": P * L**2 / (16 * EI),
        "slope right": -P * L**2 / (16 * EI),
    },
    # Simple span, uniform load.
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
    # Fixed ends, central point load.
    "fixed.center": {
        "R left": P / 2,
        "R right": P / 2,
        "M left": -P * L / 8,
        "M mid": P * L / 8,
        "v mid": P * L**3 / (192 * EI),
        "slope left": 0.0,
        "slope right": 0.0,
    },
    # Fixed ends, uniform load.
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
    # Cantilever, tip load.
    "cantilever.tip": {
        "R left": P,
        "M left": -P * L,
        "v right": P * L**3 / (3 * EI),
        "slope right": P * L**2 / (2 * EI),
    },
    # Cantilever, uniform load.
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
    # Fixed left, propped right, uniform load.
    "propped.uniform": {
        "R left": 5 * W * L / 8,
        "R right": 3 * W * L / 8,
        "M left": -W * L**2 / 8,
        "slope right": -W * L**3 / (48 * EI),
    },
    # Fixed left, propped right, central point load.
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


def _von_mises(fixed: list[int], loads: list[dict]) -> dict:
    """Run the in-house router and also return its signed nodal displacements.

    The router reports only ``max_displacement``, the largest absolute entry
    over translations and rotations, so a reversed load would give the same
    value. The solver's own result vector is captured during the router call:
    entry ``2 i`` is the transverse translation of node ``i``, positive in
    global +y (up), the same axis and sign as PyNite's ``DY``.
    """
    from digitalmodel.infrastructure.base_solvers.structural.stress.von_mises import (
        VonMisesSolver,
    )
    from digitalmodel.structural.fe.von_mises_workflow import router

    n = 4  # nodes 2 and 4 are the comparison stations
    if any(type(i) is not int for i in fixed):
        raise TypeError("fixed nodes must be integers")
    for load in loads:
        if type(load["node"]) is not int:
            raise TypeError("load node must be an integer")
        finite("magnitude", load["magnitude"])
    solved: list[dict] = []
    original_solve = VonMisesSolver.solve

    def capture(solver):
        result = original_solve(solver)
        solved.append(result)
        return result

    settings = {
        "nodes": [{"id": i, "x": L_FE * i / n, "y": 0.0} for i in range(n + 1)],
        "elements": [
            {"id": i + 1, "node1": i, "node2": i + 1, "I": I_RECT, "A": A_RECT,
             "section": "solid_rectangle"}
            for i in range(n)
        ],
        "boundary_conditions": {"fixed_nodes": fixed},
        "loads": loads,
        "material": {"E": E_STEEL, "nu": 0.3, "sigma_y": 355e6},
        "output_dir": tempfile.mkdtemp(),
    }
    with (
        warnings.catch_warnings(),
        mock.patch.object(VonMisesSolver, "solve", autospec=True, side_effect=capture),
    ):
        warnings.simplefilter("ignore")
        out = router({"von_mises": settings})["von_mises"]
    (result,) = solved
    displacements = np.asarray(result["displacements"], dtype=float)
    out["translation"] = displacements[0::2]  # node i, global +y
    return out


def _pynite_steel(fixed_right: bool, load: tuple[str, float, float]) -> dict:
    model = FEModel3D()
    if not isinstance(fixed_right, bool):
        raise TypeError("fixed_right must be boolean")
    finite("magnitude", load[1])
    in_range("station", load[2], 0, L_FE)
    model.add_material("steel", E=E_STEEL, G=E_STEEL / 2.6, nu=0.3, rho=0.0)
    # The same area as the in-house section (0.02 m^2); pure bending, so it
    # does not enter the result.
    model.add_section("rect", A=A_RECT, Iy=OUT_OF_PLANE, Iz=I_RECT, J=OUT_OF_PLANE)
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
        "w right": model.nodes["B"].DY[COMBO],  # global +y
        "w mid": member.deflection("dy", L_FE / 2),  # member along +X: local y = Y
        "max |M|": max(abs(member.max_moment("Mz")), abs(member.min_moment("Mz"))),
    }


def von_mises_rows() -> list[Row]:
    c = H_RECT / 2
    ei = E_STEEL * I_RECT
    rows = []
    # Translations are signed, global +y (up), at the same station on both
    # sides: a router node, and in PyNite the node or (fixed beam) the
    # member station x = L/2. Stresses are peak magnitudes on both sides: the router reports
    # the largest |sigma| and PyNite the largest |Mz| times c / I.
    # Cantilever, downward tip load: the tip (node 4, PyNite node B) moves down.
    out = _von_mises([0], [{"node": 4, "direction": "y", "magnitude": -P_FE}])
    pn = _pynite_steel(False, ("FY", -P_FE, L_FE))
    rows += [
        Row(
            "fe.cantilever_tip",
            "w right (m)",
            -P_FE * L_FE**3 / (3 * ei),
            out["translation"][4],
            pn["w right"],
        ),
        Row(
            "fe.cantilever_tip",
            "peak stress magnitude (Pa)",
            P_FE * L_FE * c / I_RECT,
            out["max_stress"],
            pn["max |M|"] * c / I_RECT,
        ),
    ]
    # Fixed-fixed, downward central load: midspan (node 2) moves down.
    out = _von_mises([0, 4], [{"node": 2, "direction": "y", "magnitude": -P_FE}])
    pn = _pynite_steel(True, ("FY", -P_FE, L_FE / 2))
    rows += [
        Row(
            "fe.fixed_center",
            "w mid (m)",
            -P_FE * L_FE**3 / (192 * ei),
            out["translation"][2],
            pn["w mid"],
        ),
        Row(
            "fe.fixed_center",
            "peak stress magnitude (Pa)",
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
            out["translation"][4],
            pn["w right"],
        ),
        Row(
            "fe.cantilever_moment",
            "peak stress magnitude (Pa)",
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
    # Uniform load 6 on the beam (the scout pilot's case); portal_frame cites
    # Griffel case 73.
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
    # Concentrated load (portal_frame cites Griffel case 72):
    # H = 3 P a b / (2 h L (2k + 3)).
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
# Square plate (plate_capacity.elastic_bending) against PyNite DKMQ
# --------------------------------------------------------------------------


def plate_rows(divisions: int = 8) -> list[Row]:
    from digitalmodel.fea.mesh_machine.schema import PlateCase
    from digitalmodel.structural.plate_capacity.elastic_bending import square_bending

    # Only even grids have a centre node. Bound this fixture by the reported mesh.
    if type(divisions) is not int or not 2 <= divisions <= 8 or divisions % 2:
        raise ValueError("expected even divisions from 2 to 8")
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
    # element_type="Quad" builds Quad3D elements, whose bending matrix in
    # PyNiteFEA 3.3.0 is the DKMQ formulation (Quad3D.B_b calls
    # A_Delta_inv_DKMQ), not MITC4.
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
    rigidity = e * t**3 / (12 * (1 - nu**2))
    # Both sides are signed in the load direction. square_bending reports the
    # deflection positive along the pressure. PyNite applies a positive
    # surface pressure along the quad's local +z: Quad3D stores the fixed-end
    # reactions with p = -pressure, and the load is minus those reactions.
    # Local z is global +Z for this XY mesh (the quad transformation matrix
    # is the identity), so the load-direction deflection is +DZ.
    return [
        Row(
            "plate.square_ss",
            "w centre (mm)",
            navier_square_coefficient() * q * a**4 / rigidity,
            ours,
            centre.DZ[COMBO],
        )
    ]


def navier_square_coefficient(last_odd_index: int = 1199) -> float:
    """Centre deflection coefficient of a simply supported square plate.

    Navier double series, w = alpha q a^4 / D with
    alpha = 16 / pi^6 * sum over odd m, n of
    (-1)^((m + n) / 2 - 1) / (m n (m^2 + n^2)^2).
    Odd indices through 1199 give 0.0040623527; the in-house function uses
    the rounded 0.00406.
    """
    if (
        type(last_odd_index) is not int
        or not 1 <= last_odd_index <= 1199
        or last_odd_index % 2 != 1
    ):
        raise ValueError("expected an odd index from 1 to 1199")
    m = np.arange(1, last_odd_index + 1, 2, dtype=float)[:, None]
    n = m.T
    sign = (-1.0) ** ((m + n) / 2 - 1)
    return float(16 / math.pi**6 * (sign / (m * n * (m**2 + n**2) ** 2)).sum())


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
    assert isinstance(rows, list) and rows, "no quantities compared"
    rel = in_range("rel", rel, 0, 0.01)
    abs_floor = in_range("abs_floor", abs_floor, 0, 1e-9)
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


def test_navier_coefficient_matches_published_rounding():
    # 0.00406 is the three-figure value the in-house function uses.
    assert round(navier_square_coefficient(), 5) == 0.00406
    assert navier_square_coefficient() == pytest.approx(0.0040623527, abs=1e-10)


def test_square_plate_matches_navier_and_pynite_dkmq():
    # The in-house coefficient is rounded to 0.00406 (5.8e-4 below the
    # series); DKMQ at 8 x 8 is 1.6e-4 below it. Both within 0.1 %.
    _check(plate_rows(8), rel=1e-3)


def test_pynite_quad_bending_is_dkmq():
    # The plate comparison names the element DKMQ. Pin that to the installed
    # PyNite: Quad3D.B_b must build the bending matrix through the DKMQ
    # A_Delta_inv matrix, and must not be an MITC4 formulation.
    import inspect

    from Pynite.Quad3D import Quad3D

    source = inspect.getsource(Quad3D.B_b)
    assert "A_Delta_inv_DKMQ" in source
    assert "MITC" not in source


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
    # In-house FE builder: an element between coincident nodes is refused.
    with pytest.raises(ValueError, match="must run along"):
        _von_mises_coincident()
    model = _pynite_model({"s": EI})
    model.add_node("A", 0, 0, 0)
    model.add_node("B", 0, 0, 0)
    model.add_member("M", "A", "B", "unit", "s")  # accepted at build time
    model.def_support("A", *[True] * 6)
    model.add_node_load("B", "FY", -1.0)
    with pytest.raises(Exception, match="Unstable"):
        model.analyze_linear()


def _von_mises_coincident() -> None:
    from digitalmodel.structural.fe.von_mises_workflow import router

    router(
        {
            "von_mises": {
                "nodes": [{"id": 0, "x": 0.0, "y": 0.0}, {"id": 1, "x": 0.0, "y": 0.0}],
                "elements": [
                    {"id": 1, "node1": 0, "node2": 1, "I": I_RECT, "A": A_RECT,
                     "section": "solid_rectangle"}
                ],
                "boundary_conditions": {"fixed_nodes": [0]},
                "loads": [{"node": 1, "direction": "y", "magnitude": -1.0}],
                "material": {"E": E_STEEL, "nu": 0.3, "sigma_y": 355e6},
                "output_dir": tempfile.mkdtemp(),
            }
        }
    )


def test_zero_load_cantilever_gives_zero_in_both():
    # Matched quantities: reactions, root moment, tip deflection and slope of
    # an unloaded cantilever, in digitalmodel and in PyNite.
    ours = beam_case("cantilever.tip", L, EI, 0.0)
    model = _pynite_model({"s": EI})
    model.add_node("A", 0, 0, 0)
    model.add_node("B", L, 0, 0)
    model.add_member("M", "A", "B", "unit", "s")
    model.def_support("A", *[True] * 6)
    _in_plane(model, "B")
    model.analyze_linear()  # no load at all
    a, b = model.nodes["A"], model.nodes["B"]
    assert ours.reactions == (0.0, 0.0) and a.RxnFY[COMBO] == 0.0
    assert ours.end_moments[0] == 0.0 and a.RxnMZ[COMBO] == 0.0
    assert ours.at(L).deflection == 0.0 and b.DY[COMBO] == 0.0
    assert ours.at(L).slope == 0.0 and b.RZ[COMBO] == 0.0


def test_zero_load_probes_digitalmodel_only():
    # digitalmodel-only probes; no PyNite counterpart is claimed.
    bos = solve_beam_on_supports(
        [Strip(0.0, L, 0.0)], [Support(0.0), Support(L)], ei=EI
    )
    assert bos.reactions == pytest.approx([0.0, 0.0], abs=1e-15)
    out = _von_mises([0], [{"node": 4, "direction": "y", "magnitude": 0.0}])
    assert out["max_displacement"] == 0.0 and out["max_stress"] == 0.0


# NumPy integer inputs. One cantilever for both codes: L = 8000 mm, tip load
# 16000 N down, E = 200000 MPa, Iz = 2e9 mm^4, so EI = 4e14 N mm^2, which
# exceeds the int32 range (2**31 - 1). PyNite takes E and Iz and forms E*Iz
# itself; digitalmodel takes EI as one number, so its EI is formed safely
# (float or int64) and its span, load and stations carry the integer type.
# The tip torque 1e6 N mm (G = 77000 MPa, J = 1e6 mm^4) has no digitalmodel
# counterpart and is checked as PyNite against theory only. The constants,
# the re-derived overflow arithmetic and its checker live in
# test_pynite_int32_arithmetic.py, which runs without PyNite.


def _int_cantilever(cast) -> tuple[dict[str, float], list[str]]:
    """PyNite cantilever with every input given as ``cast``; also warnings."""
    model = FEModel3D()
    model.add_material("u", E=cast(INT_E), G=cast(INT_G), nu=0.3, rho=0.0)
    model.add_section(
        "s", A=cast(10000), Iy=cast(INT_J), Iz=cast(INT_IZ), J=cast(INT_J)
    )
    model.add_node("A", cast(0), cast(0), cast(0))
    model.add_node("B", cast(INT_L), cast(0), cast(0))
    model.add_member("M", "A", "B", "u", "s")
    model.def_support("A", *[True] * 6)
    model.add_member_pt_load("M", "FY", cast(-INT_P), cast(INT_L))
    model.add_member_pt_load("M", "Mx", cast(INT_T), cast(INT_L))
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        model.analyze_linear()
        out = {
            "v mid": -model.members["M"].deflection("dy", float(INT_X)),
            "v tip": -model.nodes["B"].DY[COMBO],
            "twist": model.nodes["B"].RX[COMBO],
        }
    return {k: float(v) for k, v in out.items()}, [
        f"{w.category.__name__}: {w.message}" for w in caught
    ]


def _ours_int_cantilever(cast, ei) -> dict[str, float]:
    positive("EI", ei)
    beam = beam_case("cantilever.tip", cast(INT_L), ei, cast(INT_P))
    return {
        "v mid": beam.at(cast(INT_X)).deflection,
        "v tip": beam.at(cast(INT_L)).deflection,
    }


@pytest.mark.parametrize("cast", [np.int64, float])
def test_numpy_int64_and_float_bending_match_in_both(cast):
    ei = cast(INT_E) * cast(INT_IZ)  # 4e14 fits int64
    ours = _ours_int_cantilever(cast, ei)
    theirs, _ = _int_cantilever(cast)
    for key in ("v mid", "v tip"):
        assert ours[key] == pytest.approx(INT_CLOSED_FORM[key], rel=1e-12), key
        assert theirs[key] == pytest.approx(INT_CLOSED_FORM[key], rel=1e-9), key


@pytest.mark.parametrize("cast", [np.int64, float])
def test_pynite_tip_twist_matches_theory_pynite_only(cast):
    # digitalmodel has no torsion; PyNite against T L / (G J) only.
    theirs, _ = _int_cantilever(cast)
    assert theirs["twist"] == pytest.approx(INT_CLOSED_FORM["twist"], rel=1e-9)


def test_numpy_int32_bending_digitalmodel_right_pynite_overflows():
    # digitalmodel: int32 span, load and stations; EI formed in floating
    # point before the call (4e14 cannot be an int32).
    ours = _ours_int_cantilever(np.int32, float(np.int32(INT_E)) * np.int32(INT_IZ))
    for key in ("v mid", "v tip"):
        assert ours[key] == pytest.approx(INT_CLOSED_FORM[key], rel=1e-12), key
    # PyNite, the same beam with int32 E, Iz, L and load: overflow.
    theirs, warned = _int_cantilever(np.int32)
    # Expected row chosen by the width of 2 * np.int32(E) here.
    assert_int32_overflow_signature(theirs, warned)
    # The same model after conversion to float matches theory.
    converted, _ = _int_cantilever(lambda v: float(np.int32(v)))
    for key, value in INT_CLOSED_FORM.items():
        assert converted[key] == pytest.approx(value, rel=1e-9), key


def test_numpy_int32_probes_digitalmodel_only():
    # digitalmodel-only input probes, not matched cases.
    # Simple span, int32 span, EI and load; beam_cases.Span casts to float.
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
    # A product of int32 scalars formed by the caller wraps before
    # digitalmodel sees it: EI = 4e14 mod 2**32 = 1,105,788,928, so the
    # midspan deflection is 5.12e15 / (6 * 1105788928) = 771696.3986 mm.
    # No code can recover the lost bits.
    with np.errstate(over="ignore"):
        wrapped = np.int32(INT_E) * np.int32(INT_IZ)
    assert int(wrapped) == 1_105_788_928
    lost = _ours_int_cantilever(np.int32, wrapped)
    assert lost["v mid"] == pytest.approx(771696.3986, rel=1e-9)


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
    truss = pynite_truss()
    for bar in ("N AB", "N AC"):
        truss[bar] = -float(truss[bar])  # print tension positive on both sides
    print(
        "truss",
        truss,
        "closed form N AB 6.667 (T), N AC -8.333 (C), v C 1.05e-3",
    )
    print("inclined", pynite_inclined_cantilever())
    for cast in (np.int64, np.int32):
        print(cast.__name__, _int_cantilever(cast)[0], "closed form", INT_CLOSED_FORM)
    print(f"int32 repro ({int_promotion_bits()}-bit j*E)", int32_overflow_repro())


@pytest.mark.parametrize(
    "rows",
    [
        [],
        iter(()),
        [Row("case", "q", math.inf, 1.0, 1.0)],
        [Row("case", "q", 0.0, False, 0.0)],
        [Row("case", "q", 0.0, 0.0, np.bool_(False))],
    ],
)
def test_comparison_requires_real_finite_evidence(rows):
    with pytest.raises((AssertionError, TypeError, ValueError)):
        _check(rows)


@pytest.mark.parametrize("bad", [math.inf, True, -1.0, 1e300])
def test_invalid_tolerance_cannot_hide_a_disagreement(bad):
    rows = [Row("case", "q", 1.0, 2.0, 1.0)]
    for key in ("rel", "abs_floor"):
        with pytest.raises((TypeError, ValueError)):
            _check(rows, **{key: bad})


@pytest.mark.parametrize("support, load", [("typo", "center"), ("simple", "typo")])
def test_invalid_case_cannot_default_to_a_simple_or_unloaded_beam(support, load):
    with pytest.raises(ValueError):
        _pynite_beam(support, load)


@pytest.mark.parametrize("bad", [0, -1, True, 1.5, 2])
def test_navier_requires_a_positive_odd_index(bad):
    with pytest.raises(ValueError):
        navier_square_coefficient(bad)


@pytest.mark.parametrize("bad", [math.nan, True, -1, 3])
def test_plate_mesh_requires_a_centre_node(bad):
    with pytest.raises(ValueError):
        plate_rows(bad)


@pytest.mark.parametrize("bad", [None, math.nan, True, "", -1, 0])
def test_invalid_section_cannot_enter_a_matched_model(bad):
    with pytest.raises((TypeError, ValueError)):
        _pynite_model({"s": bad})
    with pytest.raises((TypeError, ValueError)):
        _pynite_model({"s": EI}, area=bad)
    with pytest.raises((TypeError, ValueError)):
        _ours_int_cantilever(np.int32, bad)


def test_model_supports_and_loads_cannot_silently_change_case():
    model = _pynite_model({"s": EI})
    model.add_node("A", 0, 0, 0)
    with pytest.raises(TypeError):
        _in_plane(model, "A", support_DX="False")
    with pytest.raises(TypeError):
        _pynite_steel("False", ("FY", -P_FE, L_FE))
    with pytest.raises(TypeError):
        _von_mises([False], [])
    with pytest.raises(ValueError):
        _von_mises([0], [{"node": 4, "direction": "y", "magnitude": math.nan}])


def test_report_command_prints_complete_comparable_rows():
    import subprocess

    table = subprocess.check_output([sys.executable, __file__], text=True)
    rows = [line for line in table.splitlines() if line.startswith("| ")][1:]
    assert len(rows) == 96
    assert all(line.count("|") == 7 for line in rows)
    assert "truss {'N AB': 6.66" in table and "'N AC': -8.33" in table


if __name__ == "__main__":
    main()
