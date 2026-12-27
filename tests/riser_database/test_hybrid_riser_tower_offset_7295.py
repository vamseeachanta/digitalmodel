"""Static offset of the hybrid riser tower can under its jumper loads (#7295).

The row and jumpers come from the converted public OrcaFlex example A03
"Jumper to high tower" held in docs/domains/orcaflex/examples/modular/A03/.
The checks are independent of the solver: the solved can position is
re-derived by integrating the bundle's tension along its length.
"""

from __future__ import annotations

import copy
import math

import pytest

from digitalmodel.riser_database.flexible_jumper_cases import load_jumper_rows
from digitalmodel.riser_database.hybrid_riser_tower_cases import (
    can_static_offset,
    jumper_can_load,
    load_tower_rows,
    tower_balance_with_jumpers,
)


@pytest.fixture(scope="module")
def row():
    return load_tower_rows()[0]


@pytest.fixture(scope="module")
def jumpers(row):
    return [j for j in load_jumper_rows() if j["end_b"].get("buoy_name") == row["can_name"]]


def _integrate(H, v_base, w, length, ea, n=20000):
    """Span and rise of an elastic line from its base, midpoint rule."""
    x = z = 0.0
    ds = length / n
    for i in range(n):
        vs = v_base + w * (i + 0.5) * ds
        t = math.hypot(H, vs)
        x += (H / t + H / ea) * ds
        z += (vs / t + vs / ea) * ds
    return x, z


def test_zero_can_shift_is_the_initial_position(jumpers):
    for jumper in jumpers:
        assert jumper_can_load(jumper, can_shift_m=[0.0, 0.0, 0.0]) == jumper_can_load(jumper)


def test_can_shift_moves_end_b(jumpers):
    base = jumper_can_load(jumpers[0])
    moved = jumper_can_load(jumpers[0], can_shift_m=[-10.0, 0.0, 0.0])
    assert moved["span_m"] == pytest.approx(base["span_m"] - 10.0, abs=0.05)
    assert moved["horizontal_tension_n"] < base["horizontal_tension_n"]


def test_tower_alone_stands_above_its_base(row):
    result = can_static_offset(row, [])
    top = result["bundle_top_position_m"]
    base = result["bundle_base_position_m"]
    assert result["horizontal_force_n"] == 0.0
    assert top[0] == pytest.approx(base[0], abs=1e-9)
    assert top[1] == pytest.approx(base[1], abs=1e-9)
    stretch = (result["bundle_submerged_weight_n_m"] * row["tower"]["length_m"] ** 2 / 2
               + result["base_vertical_tension_n"] * row["tower"]["length_m"]
               ) / result["bundle_axial_stiffness_n"]
    assert top[2] - base[2] == pytest.approx(row["tower"]["length_m"] + stretch, rel=1e-12)


def test_solved_can_balances_the_jumpers_and_the_bundle(row, jumpers):
    result = can_static_offset(row, jumpers)
    shift = result["can_shift_m"]
    loads = [jumper_can_load(j, can_shift_m=shift) for j in jumpers]
    fx = sum(ld["horizontal_tension_n"] * ld["horizontal_direction_on_can"][0] for ld in loads)
    fy = sum(ld["horizontal_tension_n"] * ld["horizontal_direction_on_can"][1] for ld in loads)
    H = math.hypot(fx, fy)
    assert H == pytest.approx(result["horizontal_force_n"], rel=1e-6)
    v_top = result["can_net_buoyancy_n"] - sum(ld["vertical_load_on_can_n"] for ld in loads)
    assert v_top == pytest.approx(result["top_vertical_tension_n"], rel=1e-6)
    w, ea = result["bundle_submerged_weight_n_m"], result["bundle_axial_stiffness_n"]
    length = row["tower"]["length_m"]
    assert result["base_vertical_tension_n"] == pytest.approx(v_top - w * length, rel=1e-6)
    span, rise = _integrate(H, v_top - w * length, w, length, ea)
    base, top = result["bundle_base_position_m"], result["bundle_top_position_m"]
    assert top[0] == pytest.approx(base[0] + span * fx / H, abs=1e-3)
    assert top[1] == pytest.approx(base[1] + span * fy / H, abs=1e-3)
    assert top[2] == pytest.approx(base[2] + rise, abs=1e-3)


@pytest.mark.parametrize("count,shift_x,force_n,angle", [
    (3, -72.044, 67170.238, 0.145),
    (5, -73.749, 101784.240, 0.222),
])
def test_can_moves_toward_the_host(row, jumpers, count, shift_x, force_n, angle):
    jumpers = jumpers[:count]
    result = can_static_offset(row, jumpers)
    initial = row["buoyancy_can"]["initial_position_m"]
    position = result["can_position_m"]
    assert result["can_shift_m"][0] < 0.0
    # the host ends (x = 103.5 m) lie on the -x side of the bundle base (x = 220.2 m)
    assert position[0] < initial[0]
    # the jumpers pull the bundle top past the base towards the host
    assert result["bundle_top_position_m"][0] < result["bundle_base_position_m"][0]
    # engine output pinned for the A03 rows (not a published value)
    assert result["can_shift_m"][0] == pytest.approx(shift_x, abs=1e-3)
    assert result["horizontal_force_n"] == pytest.approx(force_n, rel=1e-6)
    assert result["bundle_chord_angle_deg"] == pytest.approx(angle, abs=1e-3)
    assert 0.0 < result["horizontal_force_n"] < sum(
        jumper_can_load(j)["horizontal_tension_n"] for j in jumpers)


def test_lines_of_different_length_are_refused(row, jumpers):
    other = copy.deepcopy(row)
    other["risers"][0]["length_m"] += 1.0
    with pytest.raises(ValueError, match="same length"):
        can_static_offset(other, jumpers)


def test_heavy_can_converges_without_a_taut_trial_step(row, jumpers):
    # PR #8322 review: with this can mass the undamped fixed-point step moved the can
    # far enough that a trial position turned the production jumper taut, and the
    # function raised "not longer than its chord" though a taut-bundle equilibrium exists.
    jumpers = jumpers[:3]  # Original three-line load case for this regression.
    heavy = copy.deepcopy(row)
    heavy["buoyancy_can"]["mass_kg"] = 2915512.63468932
    result = can_static_offset(heavy, jumpers)
    assert result["can_shift_m"] == pytest.approx([-119.572, 1.853, -0.589], abs=1e-3)
    assert result["base_vertical_tension_n"] == pytest.approx(76450.0, abs=1.0)
    shift = result["can_shift_m"]
    loads = [jumper_can_load(j, can_shift_m=shift) for j in jumpers]
    fx = sum(ld["horizontal_tension_n"] * ld["horizontal_direction_on_can"][0] for ld in loads)
    fy = sum(ld["horizontal_tension_n"] * ld["horizontal_direction_on_can"][1] for ld in loads)
    H = math.hypot(fx, fy)
    w, ea = result["bundle_submerged_weight_n_m"], result["bundle_axial_stiffness_n"]
    length = heavy["tower"]["length_m"]
    span, rise = _integrate(H, result["base_vertical_tension_n"], w, length, ea)
    base, top = result["bundle_base_position_m"], result["bundle_top_position_m"]
    assert top[0] == pytest.approx(base[0] + span * fx / H, abs=1e-3)
    assert top[1] == pytest.approx(base[1] + span * fy / H, abs=1e-3)
    assert top[2] == pytest.approx(base[2] + rise, abs=1e-3)


def test_can_position_must_match(row, jumpers):
    jumper = copy.deepcopy(jumpers[0])
    jumper["end_b"]["buoy_initial_position_m"][2] -= 20
    with pytest.raises(ValueError, match="does not hang"):
        tower_balance_with_jumpers(row, [jumper])


def test_offset_refuses_emerged_stack(row):
    with pytest.raises(ValueError, match="surface"):
        can_static_offset({**row, "water_depth_m": row["tower"]["length_m"]}, [])
