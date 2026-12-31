"""MoorDyn writer for the solver-neutral case spec (#7287, other-solver slice).

A neutral mooring case with ``analysis.solver: moordyn`` is written as a
MoorDyn v2 input file and its statics are solved with MoorDyn 2.7.2.

Comparators:

* The repository elastic catenary (``marine_ops.marine_analysis.catenary``),
  itself checked against the hand calculation in
  ``tests/subsea/mooring_analysis/test_moordyn_matched_cases.py``.
* The recorded MoorDyn result of the same 76 mm chain from the single-line
  adapter (``moordyn_adapter``, 80 segments): H 402.0558 kN, T 549.6846 kN.

Line data: MoorPy 1.3.0 ``library/MoorProps_default.yaml`` (BSD-3-Clause),
76 mm nominal diameter, as written out in the matched-case test. These are
generic library curves, not a supplier's catalogue values.
"""

from __future__ import annotations

import copy
import math

import pytest

from digitalmodel.marine_ops.marine_analysis.catenary.solver import CatenaryInput, CatenarySolver
from digitalmodel.parametrics.case_spec import CaseSpecError, full_factorial
from digitalmodel.parametrics.case_spec_moordyn import (
    G,
    fairlead_positions,
    static_fairlead_loads,
    to_moordyn_input,
)

RHO = 1025.0  # kg/m^3, MoorPy library basis
BASIS_76 = "MoorPy 1.3.0 library/MoorProps_default.yaml, 76 mm (generic library curve)"
CHAIN = {  # MoorPy 1.3.0, chain, d = 76 mm
    "hydrodynamic_diameter_m": 0.1368, "mass_per_length_kg_m": 115.52,
    "axial_stiffness_kn": 494408.3482432, "drag_coefficient": 1.333,
    "added_mass_coefficient": 1.0, "axial_drag_coefficient": 0.639,
    "axial_added_mass_coefficient": 0.5, "axial_damping_ratio": 1.0,
    "property_basis": BASIS_76,
}
# Initial-condition settings of the moordyn_adapter input, so the record compares like with like.
IC = {"ic_time_step_s": 1.0, "ic_max_time_s": 300.0, "ic_threshold": 1.0e-6, "ic_drag_scale": 4.0}
DEPTH, SPAN, LENGTH = 150.0, 760.0, 800.0  # m; anchor on the seabed, fairlead at the surface


def chain_case(segments=({"length_m": LENGTH, "number_of_segments": 80},)):
    return {
        "case_id": "moordyn-chain",
        "basis": {"status": "synthetic", "statement": "generic 76 mm chain, not a design"},
        "structure": {"type": "mooring", "lines": [{
            "name": "L1",
            "anchor": {"position_m": [0.0, 0.0, -DEPTH]},
            "fairlead": {"position_m": [SPAN, 0.0, 0.0]},
            "segments": [{**CHAIN, **s} for s in segments],
        }]},
        "line_types": [],
        "environment": {"water_depth_m": DEPTH, "water_density_kg_m3": RHO},
        "soil": {"seabed_stiffness_pa_m": 3.0e6, "seabed_damping_pa_s_m": 3.0e5,
                 "seabed_friction_coefficient": 0.0},
        "load_case": {"name": "static"},
        "analysis": {"solver": "moordyn", "time_step_s": 2.0e-4, **IC},
    }


def repository_catenary():
    w = (CHAIN["mass_per_length_kg_m"] - RHO * math.pi * CHAIN["hydrodynamic_diameter_m"] ** 2 / 4) * G
    res = CatenarySolver(tolerance=1e-10).solve(CatenaryInput(
        length=LENGTH, horizontal_span=SPAN, vertical_span=DEPTH, weight_per_length=w,
        ea_stiffness=CHAIN["axial_stiffness_kn"] * 1e3, water_depth=DEPTH))
    assert res.converged
    return res.horizontal_tension / 1e3, res.total_tension_fairlead / 1e3


def test_input_file_carries_every_value_in_moordyn_units():
    text = to_moordyn_input(chain_case())
    line_type = next(row.split() for row in text.splitlines() if row.startswith("L1_1 "))
    # name, Diam, Mass/m, EA (N), BA/-zeta, EI, Cd, Ca, CdAx, CaAx
    assert [float(v) for v in line_type[1:]] == [
        0.1368, 115.52, 494408348.2432, -1.0, 0.0, 1.333, 1.0, 0.639, 0.5]
    rows = text.splitlines()
    assert any(r.split()[:5] == ["1", "Fixed", "0.0", "0.0", "-150.0"] for r in rows if r.strip())
    assert any(r.split()[:5] == ["2", "Coupled", "760.0", "0.0", "0.0"] for r in rows if r.strip())
    options = {r.split()[1]: float(r.split()[0]) for r in rows
               if len(r.split()) == 2 and not r.startswith("-")}
    assert options == {"writeLog": 0.0, "dtM": 2.0e-4, "WtrDpth": 150.0, "rho": 1025.0, "g": G,
                       "kbot": 3.0e6, "cbot": 3.0e5, "FrictionCoefficient": 0.0,
                       "dtIC": 1.0, "TmaxIC": 300.0, "threshIC": 1.0e-6, "CdScaleIC": 4.0}
    assert fairlead_positions(chain_case()) == [[760.0, 0.0, 0.0]]


def test_static_chain_matches_repository_catenary_and_adapter_record():
    pytest.importorskip("moordyn")
    out = static_fairlead_loads(chain_case())
    assert [r["line"] for r in out["lines"]] == ["L1"]
    h, t = out["lines"][0]["H_kn"], out["lines"][0]["T_kn"]
    h_cat, t_cat = repository_catenary()
    assert h == pytest.approx(h_cat, rel=5e-4)
    assert t == pytest.approx(t_cat, rel=5e-4)
    assert h == pytest.approx(402.0558, rel=2e-4)  # adapter record, 80 segments
    assert t == pytest.approx(549.6846, rel=2e-4)


def test_split_line_gives_the_same_statics_as_one_section():
    pytest.importorskip("moordyn")
    one = static_fairlead_loads(chain_case())["lines"][0]
    split = chain_case(({"length_m": 300.0, "number_of_segments": 30},
                        {"length_m": 500.0, "number_of_segments": 50}))
    text = to_moordyn_input(split)
    assert "2     Free" in text  # the join between the two sections
    result = static_fairlead_loads(split)
    two = result["lines"][0]
    assert two["H_kn"] == pytest.approx(one["H_kn"], rel=1e-3)
    assert result["static_residual"] < 1.0e-3
    assert two["T_kn"] == pytest.approx(one["T_kn"], rel=1e-3)


def test_join_on_the_chord_is_caught_as_unconverged(monkeypatch):
    """A join started on the straight chord left MoorDyn in a false state (half the tension)."""
    pytest.importorskip("moordyn")
    import digitalmodel.parametrics.case_spec_moordyn as writer

    def chord(anchor, fairlead, total, arc):
        return [a + arc / total * (f - a) for a, f in zip(anchor, fairlead)]

    monkeypatch.setattr(writer, "_initial_join", chord)
    split = chain_case(({"length_m": 300.0, "number_of_segments": 30},
                        {"length_m": 500.0, "number_of_segments": 50}))
    with pytest.raises(RuntimeError, match="did not converge"):
        static_fairlead_loads(split)


def test_worked_matrix_writes_one_input_per_case():
    cases = full_factorial(chain_case(), {
        "structure.lines.0.segments.0.length_m": [790.0, 800.0, 820.0],
        "structure.lines.0.segments.0.axial_stiffness_kn": [400000.0, 494408.3482432],
    })
    assert len(cases) == 3 * 2 == 6
    texts = {to_moordyn_input(c) for c in cases}
    assert len(texts) == 6
    for case in cases:
        assert case["case_id"] in to_moordyn_input(case)


def _without(path):
    case = chain_case()
    node = case
    *head, last = path
    for part in head:
        node = node[part]
    del node[last]
    return case


@pytest.mark.parametrize("path", [
    ("environment", "water_density_kg_m3"),
    ("environment", "water_depth_m"),
    ("analysis", "time_step_s"),
    ("structure", "lines", 0, "segments", 0, "drag_coefficient"),
    ("structure", "lines", 0, "segments", 0, "axial_damping_ratio"),
    ("structure", "lines", 0, "segments", 0, "property_basis"),
    ("structure", "lines", 0, "segments", 0, "number_of_segments"),
    ("structure", "lines", 0, "anchor"),
    ("soil", "seabed_friction_coefficient"),
])
def test_missing_value_is_refused(path):
    with pytest.raises(CaseSpecError):
        to_moordyn_input(_without(path))


@pytest.mark.parametrize("change", [
    lambda c: c["analysis"].update(solver="orcaflex"),
    lambda c: c["structure"].update(type="riser"),
    lambda c: c["environment"].update(wave={"hs_m": 2.0}),
    lambda c: c["environment"].update(current={"surface_speed_m_s": 1.0}),
    lambda c: c["structure"]["lines"][0].update(pretension_kn=500.0),
    lambda c: c["structure"]["lines"][0]["segments"][0].update(mass_per_length_te_m=0.1155),
    lambda c: c["structure"]["lines"][0]["segments"][0].update(axial_damping_n_s=1.0e5),
    lambda c: c["structure"]["lines"][0]["segments"][0].update(number_of_segments=0),
    lambda c: c["structure"]["lines"][0]["segments"][0].update(drag_coefficient=float("nan")),
    lambda c: c["line_types"].append({"name": "chain"}),
    lambda c: c["structure"]["lines"][0]["anchor"].update(position_m=[0.0, 0.0, -151.0]),
])
def test_unsupported_or_ambiguous_input_is_refused(change):
    case = copy.deepcopy(chain_case())
    change(case)
    with pytest.raises(CaseSpecError):
        to_moordyn_input(case)
