"""VonMises_Pipe required-wall search below the old grid floor (#4608).

The search interpolates the wall against von Mises stress over trial walls
t_k = t0/8 + (2*t0 - t0/8)*k/30. With k from 1 to 29 the first trial is
0.1875*t0, and np.interp clamps any thinner required wall to that point.

Hand case: OD 8.5 in, nominal wall t0 = 1.25 in (bore 6.0 in), P_i = 2,500 psi,
P_o = 0, effective tension 0, no bending, SMYS 52,000 psi, limit 0.8*SMYS =
41,600 psi. The stress follows the module's own equations, including the
closed-end wall tension T = T_eff + P_i*A_i - P_o*A_o at each trial bore (#4277):
  radial  -(P_o*D_o + P_i*D_i)/(D_o + D_i)
  hoop    (P_i - P_o)*D_o/(2t) - P_i
  axial   T/A, A = pi/4*(D_o^2 - D_i^2), D_i = D_o - 2t
The exact root of sigma_vm(t) = 41,600 psi is 0.215 in, below the old floor of
0.234 in. The search reports the grid-interpolated value, which is checked here
against the same interpolation over the extended trial walls, and against the
exact root within the grid's interpolation error. The governing independent hand
check is the 3 % band against the scalar bisection root, rather than the grid
comparator (which checks compatibility only). For these assumed case inputs,
the chord between 0.156 and 0.234 in gives a wall 2.4 % above the scalar root;
the 3 % band rounds that case-specific chord error upward. It is not a bound
for other load cases.
"""

import importlib
import logging
import math
import sys
import types

import numpy as np
import pytest

MODULES = [
    "digitalmodel.asset_integrity.custom.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.common.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.custom.PipeCapacity",
]
SMYS = 52000.0
RATIO = 0.8
LIMIT = RATIO * SMYS
D_O = 8.5
T0 = 1.25
OLD_FLOOR = T0 / 8 + (2 * T0 - T0 / 8) / 30  # 0.1875 * t0


class _Cfg(dict):
    """Mapping with the ``equivalent_pipe`` attribute the class reads."""

    equivalent_pipe = {"section_properties": {"pipe": {"SMYS": SMYS}}}


class _AttributeDict(dict):
    def __getattr__(self, name):
        if name == "equivalent_pipe":
            return _Cfg.equivalent_pipe
        raise AttributeError(name)


class _ExactSection:
    """Stand-in for the legacy sizing chain: exact annulus area and inertia."""

    def __init__(self, cfg):
        self.cfg = cfg

    def evaluate_pipe_system_properties(self):
        geometry = self.cfg["Outer_Pipe"]["Geometry"]
        d_o, d_i = geometry["Nominal_OD"], geometry["Nominal_ID"]
        self.cfg["Outer_Pipe"]["section_properties"] = {"pipe": {
            "A": math.pi / 4 * (d_o**2 - d_i**2),
            "I": math.pi / 64 * (d_o**4 - d_i**4),
        }}


@pytest.fixture
def legacy_chain(monkeypatch):
    sizing = types.ModuleType("custom.PipeSizing")
    sizing.PipeSizing = _ExactSection
    data = types.ModuleType("common.data")
    data.AttributeDict = _AttributeDict
    for name, module in (("custom", types.ModuleType("custom")), ("custom.PipeSizing", sizing),
                         ("common", types.ModuleType("common")), ("common.data", data)):
        monkeypatch.setitem(sys.modules, name, module)
    monkeypatch.setattr(importlib.import_module("digitalmodel.asset_integrity.custom.PipeSizing"),
                        "PipeSizing", _ExactSection)


def _pipe(module_name, p_i, *, p_o=0.0, axial_force=None, ratio=RATIO):
    cfg = _Cfg({
        "Outer_Pipe": {"Geometry": {"Nominal_OD": D_O, "Nominal_ID": D_O - 2 * T0,
                                    "Design_WT": T0}},
        "Design": [{
            "InternalPressure": {"Outer_Pipe": p_i},
            "ExternalPressure": {"Outer_Pipe": p_o},
            "BendingMoment": 0,
            "EffectiveTension": 0.0 if axial_force is None else None,
            "AxialForce": axial_force,
            "allowable_stress_to_yield_ratio": ratio,
        }],
    })
    cls = importlib.import_module(module_name).VonMises_Pipe
    vm = cls.__new__(cls)
    vm.cfg = cfg
    vm.init_calculate_required_properties("Outer_Pipe", 0)
    return vm


def _hand_stress(t, p_i):
    """von Mises stress at wall t with the pressure thrust on the trial bore."""
    d_i = D_O - 2 * t
    tension = p_i * math.pi / 4 * d_i**2
    area = math.pi / 4 * (D_O**2 - d_i**2)
    radial = -(p_i * d_i) / (D_O + d_i)
    hoop = p_i * D_O / (2 * t) - p_i
    axial = tension / area
    return math.sqrt(((radial - hoop) ** 2 + (hoop - axial) ** 2 + (axial - radial) ** 2) / 2)


def _hand_root(p_i):
    lo, hi = 1e-4, 2 * T0
    for _ in range(200):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if _hand_stress(mid, p_i) > LIMIT else (lo, mid)
    return (lo + hi) / 2


def _grid_value(p_i, k_min):
    walls = [T0 / 8 + (2 * T0 - T0 / 8) / 30 * k for k in range(k_min, 30)]
    stresses = [_hand_stress(t, p_i) for t in walls]
    return float(np.interp(LIMIT, stresses[::-1], walls[::-1]))


def test_hand_case_lies_below_the_old_floor():
    assert OLD_FLOOR == pytest.approx(0.234375, rel=1e-15)
    assert _hand_root(2500.0) == pytest.approx(0.21544, abs=5e-6)
    assert _hand_root(2500.0) < OLD_FLOOR


@pytest.mark.parametrize("module_name", MODULES)
def test_required_wall_below_old_floor_is_found(legacy_chain, module_name):
    result = _pipe(module_name, 2500.0).get_burst_minimum_thickness()
    exact = _hand_root(2500.0)
    assert result < OLD_FLOOR  # was clamped to 0.234375 in
    assert result == pytest.approx(_grid_value(2500.0, k_min=-1), rel=1e-9)
    # Linear interpolation over the trial walls overstates the wall (stress ~ 1/t is convex).
    assert exact <= result <= exact * 1.03


@pytest.mark.parametrize("module_name", MODULES)
def test_in_grid_result_is_unchanged(legacy_chain, module_name):
    result = _pipe(module_name, 3000.0).get_burst_minimum_thickness()
    assert result > OLD_FLOOR
    assert result == pytest.approx(_grid_value(3000.0, k_min=1), rel=1e-12)


@pytest.mark.parametrize("module_name", MODULES)
def test_required_wall_below_the_new_floor_returns_the_floor_with_a_warning(
        legacy_chain, module_name, caplog):
    # Below the floor the search returns the floor as a
    # conservative upper bound and logs a warning; it does not raise, so a nearly
    # unloaded case cannot abort evaluate_load_conditions.
    vm = _pipe(module_name, 100.0)
    with caplog.at_level(logging.WARNING):
        result = vm.get_burst_minimum_thickness()
    floor = T0 / 16
    assert result == pytest.approx(floor, rel=1e-12)
    assert result >= _hand_root(100.0)  # thicker than required: conservative
    assert "below the search floor of 0.078 in" in caplog.text
    assert vm.t == T0  # the wall is restored


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_arg", [3500.0, 100.0], ids=["in-grid", "below-floor"])
def test_internal_pressure_argument_is_restored(legacy_chain, module_name, p_arg):
    # The internal_pressure argument overwrote P_i, and the exit paths restored
    # P_o instead, so the load case's P_i leaked into later calls.
    vm = _pipe(module_name, 3000.0)
    vm.get_burst_minimum_thickness(internal_pressure=p_arg)
    assert vm.P_i == 3000.0
    assert vm.get_burst_minimum_thickness() == pytest.approx(
        _grid_value(3000.0, k_min=1), rel=1e-12)


@pytest.mark.parametrize("module_name", MODULES)
def test_nonmonotone_stress_uses_first_crossing(legacy_chain, module_name):
    vm = _pipe(module_name, 5000.0, p_o=5000.0, axial_force=-110.0, ratio=0.08)
    floor, next_wall = T0 / 16, T0 / 8
    # Equal pressures and zero bending reduce the equations to abs(P + T/A).
    # The force conversion is independently expressed in N per lbf.
    tension = -110000.0 / 4.4482216152605

    def hand_stress(wall):
        area = math.pi * wall * (D_O - wall)
        return abs(5000.0 + tension / area)

    first_stress, next_stress = hand_stress(floor), hand_stress(next_wall)
    limit = 0.08 * SMYS
    assert first_stress > limit > next_stress
    assert hand_stress(next_wall) < hand_stress(2 * T0 - T0 / 16)
    expected = floor + (next_wall - floor) * (first_stress - limit) / (
        first_stress - next_stress)
    result = vm.get_burst_minimum_thickness()
    assert floor < result < next_wall
    assert result == pytest.approx(expected, rel=1e-12)
    assert hand_stress(result) <= limit
    vm.t = result
    assert vm.get_stress() <= limit


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("ratio", [0.8, 0.08], ids=["41600-psi", "4160-psi"])
def test_floor_warning_uses_floor_stress_for_nonmonotone_curve(
        legacy_chain, module_name, ratio, caplog):
    # A supplied wall force of -12,500 lbf (4.4482216152605 N per lbf) stays fixed.
    # Equal pressures with only the closed-end thrust would give zero stress.
    vm = _pipe(module_name, 5000.0, p_o=5000.0, ratio=ratio,
               axial_force=-12.5 * 4.4482216152605)
    floor = T0 / 16
    floor_stress = abs(5000.0 - 12500.0 / (math.pi * floor * (D_O - floor)))
    with caplog.at_level(logging.WARNING):
        result = vm.get_burst_minimum_thickness()
    assert result == pytest.approx(floor, rel=1e-12)
    assert f"stress at the floor is {floor_stress:.0f} psi" in caplog.text
    assert f"limit of {ratio * SMYS:.0f} psi" in caplog.text
    assert vm.t == T0
    assert vm.P_i == vm.P_o == 5000.0


@pytest.mark.parametrize("module_name", MODULES)
def test_floor_at_limit_returns_floor_with_warning(legacy_chain, module_name, caplog):
    vm = _pipe(module_name, 2200.0)
    vm.t = T0 / 16
    floor_stress = vm.get_stress()
    vm.t = T0
    vm.section_properties = {"SMYS": floor_stress}
    vm.loads["allowable_stress_to_yield_ratio"] = 1.0
    with caplog.at_level(logging.WARNING):
        result = vm.get_burst_minimum_thickness()
    assert result == pytest.approx(T0 / 16, rel=1e-12)
    assert "stress at the floor is" in caplog.text


@pytest.mark.parametrize("module_name", MODULES)
def test_interpolated_wall_is_checked_against_limit(legacy_chain, module_name, monkeypatch):
    vm = _pipe(module_name, 2200.0)
    floor, next_wall = T0 / 16, T0 / 8

    def concave_stress():
        fraction = (vm.t - floor) / (next_wall - floor)
        return LIMIT * (2 - min(fraction, 1.0) ** 2 * 2)

    monkeypatch.setattr(vm, "get_stress", concave_stress)
    result = vm.get_burst_minimum_thickness()
    vm.t = result
    assert floor < result <= next_wall
    assert vm.get_stress() <= LIMIT
