"""Steady current in the MoorDyn writer for the neutral case spec (#7287).

``environment.current`` (``surface_speed_m_s``, ``heading_deg``, ``profile``
as ``[[depth_m, factor], ...]``) is written as MoorDyn 2.7.2 ``Currents = 1``
with a ``current_profile.txt`` beside the input file (MoorDyn-C water
kinematics documentation, "Currents = 1 (Steady Currents Grid)", tag v2.7.2).

Comparators (none imports the writer):

* The profile rows, worked by hand from the case: z = -depth,
  ux = U f cos(heading), uy = U f sin(heading).
* Transverse drag on a neutrally buoyant line held level between two points
  at the same depth, in a uniform current normal to the chord. By symmetry
  each end takes half of the transverse drag, and MoorDyn's drag per unit
  length is 0.5 rho Cd d |u_n| u_n. For a shallow parabola of sag s over span
  X the force at each end is (q0 / 2) * integral of cos^2(theta) dx, with
  q0 = 0.5 rho Cd d U^2, evaluated here by the midpoint rule.

Line data are invented example inputs (generic 0.1 m line), not a product.
"""

from __future__ import annotations

import copy
import math

import pytest

from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.case_spec_moordyn import (
    static_fairlead_loads,
    to_moordyn_current_profile,
    to_moordyn_input,
)

RHO = 1025.0  # kg/m^3, example input
D, CD = 0.1, 1.2  # m, -; example inputs
DEPTH, Z_LINE, SPAN = 100.0, -50.0, 100.0  # m
LENGTH = SPAN * 1.0005  # m, unstretched; a shallow sag
U = 1.0  # m/s, example input


def level_line_case(current):
    line = {
        "hydrodynamic_diameter_m": D,
        "mass_per_length_kg_m": RHO * math.pi * D**2 / 4.0,  # neutrally buoyant
        "axial_stiffness_kn": 1.0e6, "drag_coefficient": CD,
        "added_mass_coefficient": 1.0, "axial_drag_coefficient": 0.0,
        "axial_added_mass_coefficient": 0.0, "axial_damping_ratio": 1.0,
        "property_basis": "invented example line, not a product",
        "length_m": LENGTH, "number_of_segments": 40,
    }
    env = {"water_depth_m": DEPTH, "water_density_kg_m3": RHO}
    if current is not None:
        env["current"] = current
    return {
        "case_id": "moordyn-current",
        "basis": {"status": "synthetic", "statement": "level line in current, not a design"},
        "structure": {"type": "mooring", "lines": [{
            "name": "L1",
            "anchor": {"position_m": [0.0, 0.0, Z_LINE]},
            "fairlead": {"position_m": [SPAN, 0.0, Z_LINE]},
            "segments": [line],
        }]},
        "line_types": [],
        "environment": env,
        "soil": {"seabed_friction_coefficient": 0.0},
        "load_case": {"name": "current"},
        "analysis": {"solver": "moordyn", "time_step_s": 1.0e-4, "ic_time_step_s": 0.5,
                     "ic_max_time_s": 300.0, "ic_threshold": 1.0e-7, "ic_drag_scale": 1.0},
    }


PROFILE = [[0.0, 1.0], [40.0, 0.6], [100.0, 0.2]]


def test_profile_file_rows_worked_by_hand():
    case = level_line_case({"surface_speed_m_s": 1.5, "heading_deg": 30.0, "profile": PROFILE})
    rows = [r.split() for r in to_moordyn_current_profile(case).splitlines()[3:] if r.strip()]
    c, s = math.cos(math.radians(30.0)), math.sin(math.radians(30.0))
    expected = [(-100.0, 0.2), (-40.0, 0.6), (0.0, 1.0)]  # ascending z, as MoorDyn reads it
    assert len(rows) == 3
    for row, (z, f) in zip(rows, expected):
        assert [float(v) for v in row] == pytest.approx([z, 1.5 * f * c, 1.5 * f * s, 0.0],
                                                        abs=1e-12)
    options = {r.split()[1]: r.split()[0] for r in to_moordyn_input(case).splitlines()
               if len(r.split()) == 2 and not r.startswith("-")}
    assert options["Currents"] == "1"


def test_still_water_case_writes_no_current():
    case = level_line_case(None)
    assert to_moordyn_current_profile(case) is None
    assert "Currents" not in to_moordyn_input(case)


def _hand_end_force():
    """(q0 / 2) * integral of cos^2(theta) dx over a parabola of arc length LENGTH."""
    def arc(s):
        n = 4000
        return sum(math.sqrt(1.0 + (4.0 * s * (SPAN - 2.0 * x) / SPAN**2) ** 2) * SPAN / n
                   for x in ((i + 0.5) * SPAN / n for i in range(n)))
    lo, hi = 0.0, 0.1 * SPAN
    for _ in range(60):
        mid = 0.5 * (lo + hi)
        lo, hi = (mid, hi) if arc(mid) < LENGTH else (lo, mid)
    sag, n = 0.5 * (lo + hi), 4000
    integral = sum(1.0 / (1.0 + (4.0 * sag * (SPAN - 2.0 * x) / SPAN**2) ** 2) * SPAN / n
                   for x in ((i + 0.5) * SPAN / n for i in range(n)))
    return 0.5 * (0.5 * RHO * CD * D * U**2) * integral / 1e3  # kN


def test_transverse_drag_on_a_level_line_matches_hand_value():
    pytest.importorskip("moordyn")
    case = level_line_case({"surface_speed_m_s": U, "heading_deg": 90.0,
                            "profile": [[0.0, 1.0], [DEPTH, 1.0]]})
    out = static_fairlead_loads(case)
    fx, fy, fz = out["lines"][0]["F_kn"]
    hand = _hand_end_force()  # about 3.07 kN for the 100 m line
    assert hand == pytest.approx(0.5 * 0.5 * RHO * CD * D * U**2 * SPAN / 1e3, rel=0.01)
    assert fy == pytest.approx(hand, rel=0.01)  # pulled downstream, towards +y
    assert abs(fz) < 0.01 * hand  # neutral buoyancy: no vertical load


@pytest.mark.parametrize("current, message", [
    ({"surface_speed_m_s": 1.0}, "heading_deg"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0}, "profile"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0, "profile": [[0.0, 1.0], [50.0, 1.0]]},
     "seabed"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0, "profile": [[5.0, 1.0], [100.0, 1.0]]},
     "depth 0"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0, "profile": [[0.0, 0.8], [100.0, 1.0]]},
     "factor 1"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0,
      "profile": [[0.0, 1.0], [60.0, 1.0], [40.0, 1.0], [100.0, 1.0]]}, "increasing"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0, "profile": [[0.0, 1.0], [100.0, -0.1]]},
     ">= 0"),
    ({"surface_speed_m_s": -1.0, "heading_deg": 0.0, "profile": [[0.0, 1.0], [100.0, 1.0]]},
     ">= 0"),
    ({"surface_speed_m_s": 1.0, "heading_deg": 0.0, "profile": [[0.0, 1.0], [100.0, 1.0]],
      "rotation_deg": 5.0}, "not read"),
])
def test_incomplete_or_extrapolated_current_is_refused(current, message):
    case = level_line_case(current)
    with pytest.raises(CaseSpecError, match=message):
        to_moordyn_input(copy.deepcopy(case))


def test_short_hold_in_current_is_caught_as_unsettled():
    # MoorDyn 2.7.2 applies the current only after its initial-condition solve, so a
    # 2 s hold leaves the line still moving towards its deflected shape.
    pytest.importorskip("moordyn")
    case = level_line_case({"surface_speed_m_s": U, "heading_deg": 90.0,
                            "profile": [[0.0, 1.0], [DEPTH, 1.0]]})
    with pytest.raises(RuntimeError, match="has not settled"):
        static_fairlead_loads(case, hold_s=2.0)
