"""PyNite (PyNiteFEA, MIT) pilot against two in-house frame examples.

Optional: PyNite is not a dependency of digitalmodel. Install it with
``uv pip install PyNiteFEA`` to run this script. The test in
``tests/scripts/test_pynite_frame_pilot.py`` skips when it is absent.

Cases repeat worked examples pinned in
``tests/structural/structural_analysis/test_beam_cases.py``:

* ``portal``: pinned symmetric portal, Griffel (1970), Beam Formulas, case 73,
  span 12, height 6, beam EI 36000, column EI 18000, uniform load 6.
* ``three_span``: continuous beam, three-moment equation, Clapeyron (1857),
  spans 6/8/4 with EI 12000/24000/12000, uniform loads 12 and 16 on the
  outer spans.

The in-house solver uses Euler-Bernoulli bending without axial shortening, so
the PyNite members carry a very large area and the frames are held in plane.
Loads are positive down in the in-house convention; PyNite loads are applied
as negative global Y. PyNite reports a sagging ``Mz`` as negative on a member
running in +x, so its moments are negated. A column running in +Y has local y
along global -X, so its local ``dy`` is negated to give rightward sway. The
inward base reaction at the left pin is the in-house horizontal thrust.

Run ``python scripts/oss_pilots/pynite_frame_pilot.py`` to print the table.
"""

from __future__ import annotations

import time
from dataclasses import dataclass

from digitalmodel.structural.structural_analysis.beam_cases import (
    LineLoad,
    Span,
    continuous_beam,
    portal_frame,
)

AXIAL_AREA = 1.0e9  # suppresses axial shortening, matching the in-house model
OUT_OF_PLANE = 1.0e6  # Iy and J for a planar frame; any positive value works


@dataclass(frozen=True)
class Row:
    case: str
    quantity: str
    in_house: float
    pynite: float

    @property
    def rel_diff(self) -> float:
        scale = max(abs(self.in_house), 1e-12)
        return abs(self.pynite - self.in_house) / scale


def _model(ei_by_section: dict[str, float]):
    from Pynite import FEModel3D

    model = FEModel3D()
    model.add_material("unit", E=1.0, G=1.0, nu=0.3, rho=0.0)
    for name, ei in ei_by_section.items():
        model.add_section(name, A=AXIAL_AREA, Iy=OUT_OF_PLANE, Iz=ei, J=OUT_OF_PLANE)
    return model


def _hold_in_plane(model, node: str, **fixed: bool) -> None:
    model.def_support(node, support_DZ=True, support_RX=True, support_RY=True, **fixed)


def pynite_portal() -> dict[str, float]:
    """Griffel case 73 portal in PyNite; returns the quantities pinned in tests."""
    model = _model({"beam": 36000.0, "column": 18000.0})
    for name, x, y in (("A", 0, 0), ("B", 0, 6), ("C", 12, 6), ("D", 12, 0)):
        model.add_node(name, x, y, 0)
    model.add_member("colL", "A", "B", "unit", "column")
    model.add_member("beam", "B", "C", "unit", "beam")
    model.add_member("colR", "D", "C", "unit", "column")
    _hold_in_plane(model, "A", support_DX=True, support_DY=True)
    _hold_in_plane(model, "D", support_DX=True, support_DY=True)
    _hold_in_plane(model, "B")
    _hold_in_plane(model, "C")
    model.add_member_dist_load("beam", "FY", -6.0, -6.0)
    model.analyze_linear()
    beam = model.members["beam"]
    column = model.members["colL"]
    return {
        "horizontal thrust": model.nodes["A"].RxnFX["Combo 1"],
        "midspan deflection": -beam.deflection("dy", 6.0),
        "knee moment": -beam.moment("Mz", 0.0),
        "midspan moment": -beam.moment("Mz", 6.0),
        "column sway at z=3": -column.deflection("dy", 3.0),
    }


def in_house_portal() -> dict[str, float]:
    frame = portal_frame(Span(12, 36000, (LineLoad(0, 12, 6, 6),)), 6, 18000)
    return {
        "horizontal thrust": frame.horizontal,
        "midspan deflection": frame.beam.at(6).deflection,
        "knee moment": frame.beam.end_moments[0],
        "midspan moment": frame.beam.at(6).moment,
        "column sway at z=3": frame.column(3).deflection,
    }


THREE_SPAN = (
    (6.0, 12000.0, 12.0),
    (8.0, 24000.0, 0.0),
    (4.0, 12000.0, 16.0),
)


def pynite_three_span() -> dict[str, float]:
    model = _model({f"s{i}": ei for i, (_, ei, _) in enumerate(THREE_SPAN)})
    x = 0.0
    model.add_node("N0", 0, 0, 0)
    for i, (length, _, w) in enumerate(THREE_SPAN):
        x += length
        model.add_node(f"N{i + 1}", x, 0, 0)
        model.add_member(f"M{i}", f"N{i}", f"N{i + 1}", "unit", f"s{i}")
        if w:
            model.add_member_dist_load(f"M{i}", "FY", -w, -w)
    _hold_in_plane(model, "N0", support_DX=True, support_DY=True)
    for i in range(1, len(THREE_SPAN) + 1):
        _hold_in_plane(model, f"N{i}", support_DY=True)
    model.analyze_linear()
    middle = model.members["M1"]
    reactions = [model.nodes[f"N{i}"].RxnFY["Combo 1"] for i in range(4)]
    return {
        "support moment M1": -middle.moment("Mz", 0.0),
        "support moment M2": -middle.moment("Mz", 8.0),
        "reaction R0": reactions[0],
        "reaction R1": reactions[1],
        "sum of reactions": sum(reactions),
    }


def in_house_three_span() -> dict[str, float]:
    spans = [
        Span(length, ei, (LineLoad(0, length, w, w),) if w else ())
        for length, ei, w in THREE_SPAN
    ]
    beam = continuous_beam(spans)
    m1, m2 = beam.spans[1].end_moments
    return {
        "support moment M1": m1,
        "support moment M2": m2,
        "reaction R0": beam.reactions[0],
        "reaction R1": beam.reactions[1],
        "sum of reactions": sum(beam.reactions),
    }


def pynite_square_plate(divisions: int = 16, element_type: str = "Quad") -> dict:
    """Simply supported square plate, uniform pressure, PyNite plate elements.

    Same case family as ``fea/mesh_machine`` section 1: a = 1000 mm,
    t = 10 mm, E = 200000 MPa, nu = 0.3, q = 0.01 MPa. Edges carry only the
    transverse restraint. The comparator is the rounded Navier coefficient
    0.00406 q a^4 / D used by ``plate_capacity.elastic_bending.square_bending``.
    This is a representation check of PyNite against a closed form, not a
    cross-solver validation of the CalculiX S8R ladder.
    """
    from Pynite import FEModel3D

    a, t, e, nu, q = 1000.0, 10.0, 200000.0, 0.3, 0.01
    rigidity = e * t**3 / (12 * (1 - nu**2))
    model = FEModel3D()
    model.add_material("steel", e, e / (2 * (1 + nu)), nu, 0.0)
    model.add_rectangle_mesh(
        "P", a / divisions, a, a, t, "steel", plane="XY", element_type=element_type
    )
    model.meshes["P"].generate()
    for name, node in model.nodes.items():
        if min(node.X, a - node.X, node.Y, a - node.Y) < 1e-6:
            model.def_support(name, True, True, True, False, False, False)
    if element_type == "Quad":
        for name in model.quads:
            model.add_quad_surface_pressure(name, q)
    else:
        for name in model.plates:
            model.add_plate_surface_pressure(name, q)
    start = time.perf_counter()
    model.analyze_linear(check_stability=False)
    elapsed = time.perf_counter() - start
    centre = min(
        model.nodes.values(), key=lambda n: (n.X - a / 2) ** 2 + (n.Y - a / 2) ** 2
    )
    w = abs(centre.DZ["Combo 1"])
    w_ref = 0.00406 * q * a**4 / rigidity
    return {"w_mm": w, "w_ref_mm": w_ref, "ratio": w / w_ref, "seconds": elapsed}


def _timed(fn, repeat: int = 5) -> tuple[dict[str, float], float]:
    best = float("inf")
    for _ in range(repeat):
        start = time.perf_counter()
        out = fn()
        best = min(best, time.perf_counter() - start)
    return out, best


def compare() -> tuple[list[Row], dict[str, tuple[float, float]]]:
    rows: list[Row] = []
    times: dict[str, tuple[float, float]] = {}
    for case, ours, theirs in (
        ("portal", in_house_portal, pynite_portal),
        ("three_span", in_house_three_span, pynite_three_span),
    ):
        a, ta = _timed(ours)
        b, tb = _timed(theirs)
        times[case] = (ta, tb)
        rows += [Row(case, k, a[k], b[k]) for k in a]
    return rows, times


def main() -> None:
    from importlib.metadata import version

    rows, times = compare()
    print(f"PyNiteFEA {version('PyNiteFEA')}")
    print("| case | quantity | in-house | PyNite | rel. diff |")
    print("|---|---|---:|---:|---:|")
    for r in rows:
        print(
            f"| {r.case} | {r.quantity} | {r.in_house:.6g} | {r.pynite:.6g} "
            f"| {r.rel_diff:.1e} |"
        )
    print()
    print("| case | in-house time (ms) | PyNite time (ms) |")
    print("|---|---:|---:|")
    for case, (ta, tb) in times.items():
        print(f"| {case} | {ta * 1e3:.2f} | {tb * 1e3:.2f} |")
    print()
    print("| plate element | divisions | w PyNite (mm) | w ref (mm) | ratio | solve (ms) |")
    print("|---|---:|---:|---:|---:|---:|")
    for element in ("Quad", "Rect"):
        for n in (8, 16, 24):
            r = pynite_square_plate(n, element)
            print(
                f"| {element} | {n} | {r['w_mm']:.4f} | {r['w_ref_mm']:.4f} "
                f"| {r['ratio']:.4f} | {r['seconds'] * 1e3:.0f} |"
            )


if __name__ == "__main__":
    main()
