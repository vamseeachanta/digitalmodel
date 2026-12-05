"""VonMises_Pipe required-wall search below the old grid floor (#4608).

The search interpolates the wall against von Mises stress over trial walls
t_k = t0/8 + (2*t0 - t0/8)*k/30. With k from 1 to 29 the first trial is
0.1875*t0, and np.interp clamps any thinner required wall to that point.

Hand case: OD 8.5 in, nominal wall t0 = 1.25 in (bore 6.0 in), P_i = 2,200 psi,
P_o = 0, effective tension 0, no bending, SMYS 52,000 psi, limit 0.8*SMYS =
41,600 psi. The stress follows the module's own equations, including its wall
tension T = T_eff + P_i*D_i0 - P_o*D_o fixed at the nominal bore D_i0:
  radial  -(P_o*D_o + P_i*D_i)/(D_o + D_i)
  hoop    (P_i - P_o)*D_o/(2t) - P_i
  axial   T/A, A = pi/4*(D_o^2 - D_i^2), D_i = D_o - 2t
The exact root of sigma_vm(t) = 41,600 psi is 0.2108 in, below the old floor of
0.2344 in. The search reports the grid-interpolated value, which is checked here
against the same interpolation over the extended trial walls, and against the
exact root within the grid's interpolation error.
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


def _pipe(module_name, p_i):
    cfg = _Cfg({
        "Outer_Pipe": {"Geometry": {"Nominal_OD": D_O, "Nominal_ID": D_O - 2 * T0,
                                    "Design_WT": T0}},
        "Design": [{
            "InternalPressure": {"Outer_Pipe": p_i},
            "ExternalPressure": {"Outer_Pipe": 0.0},
            "BendingMoment": 0,
            "EffectiveTension": 0.0,
            "AxialForce": None,
            "allowable_stress_to_yield_ratio": RATIO,
        }],
    })
    cls = importlib.import_module(module_name).VonMises_Pipe
    vm = cls.__new__(cls)
    vm.cfg = cfg
    vm.init_calculate_required_properties("Outer_Pipe", 0)
    return vm


def _hand_stress(t, p_i):
    """von Mises stress at wall t with the wall tension fixed at the nominal bore."""
    tension = p_i * (D_O - 2 * T0)
    d_i = D_O - 2 * t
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
    assert _hand_root(2200.0) == pytest.approx(0.21079, abs=5e-6)
    assert _hand_root(2200.0) < OLD_FLOOR


@pytest.mark.parametrize("module_name", MODULES)
def test_required_wall_below_old_floor_is_found(legacy_chain, module_name):
    result = _pipe(module_name, 2200.0).get_burst_minimum_thickness()
    exact = _hand_root(2200.0)
    assert result < OLD_FLOOR  # was clamped to 0.234375 in
    assert result == pytest.approx(_grid_value(2200.0, k_min=-1), rel=1e-9)
    # Linear interpolation over the trial walls overstates the wall (stress ~ 1/t is convex).
    assert exact <= result <= exact * 1.03


@pytest.mark.parametrize("module_name", MODULES)
def test_in_grid_result_is_unchanged(legacy_chain, module_name):
    result = _pipe(module_name, 2500.0).get_burst_minimum_thickness()
    assert result > OLD_FLOOR
    assert result == pytest.approx(_grid_value(2500.0, k_min=1), rel=1e-12)


@pytest.mark.parametrize("module_name", MODULES)
def test_required_wall_below_the_new_floor_returns_the_floor_with_a_warning(
        legacy_chain, module_name, caplog):
    # Desk ruling on #4622: below the floor the search returns the floor as a
    # conservative upper bound and logs a warning; it does not raise, so a nearly
    # unloaded case cannot abort evaluate_load_conditions.
    vm = _pipe(module_name, 100.0)
    with caplog.at_level(logging.WARNING):
        result = vm.get_burst_minimum_thickness()
    floor = T0 / 16
    assert result == pytest.approx(floor, rel=1e-12)
    assert result >= _hand_root(100.0)  # thicker than required: conservative
    assert "below the search floor of 0.0781 in" in caplog.text
    assert vm.t == T0  # the wall is restored


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("p_arg", [3000.0, 100.0], ids=["in-grid", "below-floor"])
def test_internal_pressure_argument_is_restored(legacy_chain, module_name, p_arg):
    # The internal_pressure argument overwrote P_i, and the exit paths restored
    # P_o instead, so the load case's P_i leaked into later calls.
    vm = _pipe(module_name, 2500.0)
    vm.get_burst_minimum_thickness(internal_pressure=p_arg)
    assert vm.P_i == 2500.0
    assert vm.get_burst_minimum_thickness() == pytest.approx(
        _grid_value(2500.0, k_min=1), rel=1e-12)
