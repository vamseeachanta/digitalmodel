"""Required-thickness searches refuse a wall thicker than their trial grid (#4626).

Both searches interpolate over a fixed trial grid with np.interp, which clamps to
the end point when the target lies outside it. At the thick end that returns a
wall thinner than required, which is unconservative and gives no sign of it.

1. VonMises_Pipe.get_burst_minimum_thickness: trial walls run up to
   t0/8 + (2*t0 - t0/8)*29/30 = 1.9375*t0. Hand case: OD 8.5 in, t0 = 0.25 in
   (bore 8.0 in), P_o = 0, effective tension 0, no bending, limit 0.8*52,000 =
   41,600 psi. The module's stress (wall tension fixed at the nominal bore) at the
   top trial wall 0.484375 in is 46,457 psi at P_i = 6,000 psi, above the limit,
   so the required wall is above the grid; at 5,000 psi it is 38,714 psi (in grid).
2. API_TR_5C3.get_collapse_minimum_thickness: trial D/t runs from 0.795*(D/t0) to
   29.705*(D/t0); collapse pressure falls with x = D/t. Since #4634 it is the
   API TR 5C3 regime curve, called below as the comparator. Hand case: OD 10.75 in,
   t0 = 0.5 in, SMYS 80,000 psi. The thickest trial is D/t = 17.0925 (wall
   0.62893 in), where Pc = 7,079.5 psi (plastic). At P_o = 15,000 psi the exact
   required wall is 1.12569 in (yield regime); the old search returned 0.62893 in.
"""

import importlib
import math
import sys
import types

import numpy as np
import pytest

from digitalmodel.structural.pipe_capacity.api_tr_5c3 import collapse_pressure as _api_tr_5c3

MODULES = [
    "digitalmodel.asset_integrity.custom.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.common.PipeCapacity",
    "digitalmodel.structural.pipe_capacity.custom.PipeCapacity",
]
SMYS = 52000.0
RATIO = 0.8
LIMIT = RATIO * SMYS


# --- VonMises_Pipe -----------------------------------------------------------

VM_OD = 8.5
VM_T0 = 0.25
VM_TOP = VM_T0 / 8 + (2 * VM_T0 - VM_T0 / 8) / 30 * 29  # 1.9375 * t0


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


def _vm_pipe(module_name, p_i):
    cfg = _Cfg({
        "Outer_Pipe": {"Geometry": {"Nominal_OD": VM_OD, "Nominal_ID": VM_OD - 2 * VM_T0,
                                    "Design_WT": VM_T0}},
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


def _vm_stress(t, p_i):
    tension = p_i * (VM_OD - 2 * VM_T0)
    d_i = VM_OD - 2 * t
    area = math.pi / 4 * (VM_OD**2 - d_i**2)
    radial = -(p_i * d_i) / (VM_OD + d_i)
    hoop = p_i * VM_OD / (2 * t) - p_i
    axial = tension / area
    return math.sqrt(((radial - hoop) ** 2 + (hoop - axial) ** 2 + (axial - radial) ** 2) / 2)


def _vm_grid_value(p_i):
    walls = [VM_T0 / 8 + (2 * VM_T0 - VM_T0 / 8) / 30 * k for k in range(-1, 30)]
    stresses = [_vm_stress(t, p_i) for t in walls]
    return float(np.interp(LIMIT, stresses[::-1], walls[::-1]))


def test_vm_hand_case_brackets_the_grid_top():
    assert VM_TOP == pytest.approx(0.484375, rel=1e-15)
    assert _vm_stress(VM_TOP, 6000.0) == pytest.approx(46457, abs=1)
    assert _vm_stress(VM_TOP, 5000.0) == pytest.approx(38714, abs=1)


@pytest.mark.parametrize("module_name", MODULES)
def test_vm_required_wall_above_grid_top_is_refused(legacy_chain, module_name):
    vm = _vm_pipe(module_name, 6000.0)
    with pytest.raises(ValueError, match=r"above the search ceiling of 0\.4844 in"):
        vm.get_burst_minimum_thickness()  # was a silent 0.484375 in
    assert vm.t == VM_T0


@pytest.mark.parametrize("module_name", MODULES)
def test_vm_ceiling_refusal_restores_an_internal_pressure_argument(legacy_chain, module_name):
    vm = _vm_pipe(module_name, 5000.0)
    with pytest.raises(ValueError, match="above the search ceiling"):
        vm.get_burst_minimum_thickness(internal_pressure=6000.0)
    assert vm.P_i == 5000.0  # the load case's P_i, not the argument
    assert vm.t == VM_T0


@pytest.mark.parametrize("module_name", MODULES)
def test_vm_in_grid_result_is_unchanged(legacy_chain, module_name):
    result = _vm_pipe(module_name, 5000.0).get_burst_minimum_thickness()
    assert result < VM_TOP
    assert result == pytest.approx(_vm_grid_value(5000.0), rel=1e-12)


# --- API_TR_5C3 --------------------------------------------------------------

C_OD = 10.75
C_T0 = 0.5


C_SMYS = 80000.0


def _collapse_pressure(d_over_t):
    return _api_tr_5c3(d_over_t, C_SMYS).pressure


def _collapse_trials():
    r = C_OD / C_T0
    return [r / 2 + (30 * r - r / 2) / 100 * k for k in range(1, 100)]


def _collapse(module_name, p_o):
    cfg = {
        "Outer_Pipe": {"Geometry": {"Nominal_OD": C_OD, "Nominal_ID": C_OD - 2 * C_T0,
                                    "Design_WT": C_T0},
                       "Material": {"SMYS": C_SMYS}},
        "Design": [{"InternalPressure": {"Outer_Pipe": 0.0},
                    "ExternalPressure": {"Outer_Pipe": p_o}}],
    }
    return importlib.import_module(module_name).API_TR_5C3(cfg, "Outer_Pipe", 0)


def _collapse_exact_wall(p_o):
    lo, hi = 1.0001, 1000.0
    for _ in range(200):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if _collapse_pressure(mid) > p_o else (lo, mid)
    return C_OD / ((lo + hi) / 2)


def _collapse_grid_wall(p_o):
    trials = _collapse_trials()
    pressures = [_collapse_pressure(x) for x in trials]
    return C_OD / float(np.interp(p_o, pressures[::-1], trials[::-1]))


def test_collapse_hand_case():
    first = _collapse_trials()[0]
    assert first == pytest.approx(17.0925, rel=1e-12)
    assert _collapse_pressure(first) == pytest.approx(7079.5, abs=0.1)
    assert C_OD / first == pytest.approx(0.628931, abs=1e-6)
    assert _collapse_exact_wall(15000.0) == pytest.approx(1.12569, abs=1e-5)


@pytest.mark.parametrize("module_name", MODULES)
def test_collapse_wall_above_grid_is_refused(module_name):
    api = _collapse(module_name, 15000.0)
    with pytest.raises(ValueError, match=r"above the search ceiling of 0\.6289 in"):
        api.get_collapse_minimum_thickness()  # was a silent 0.6289 in, required 1.1257 in
    assert api.P_o == 15000.0
    assert api.d_over_t == pytest.approx(C_OD / C_T0)


@pytest.mark.parametrize("module_name", MODULES)
def test_collapse_in_grid_result_is_the_root_solve(module_name):
    # #4629 replaced the in-grid linear interpolation with a root solve, so the
    # in-grid result is the exact root, no longer the interpolated grid value.
    result = _collapse(module_name, 3000.0).get_collapse_minimum_thickness()
    assert result == pytest.approx(_collapse_exact_wall(3000.0), rel=1e-9)
    assert result > _collapse_grid_wall(3000.0)


@pytest.mark.parametrize("module_name", MODULES)
def test_collapse_thin_edge_is_kept(module_name):
    """Below the thinnest trial (external pressure about 0.18 psi or less, including
    zero) the search still returns the thinnest trial wall. That clamp is conservative
    and load cases with no external pressure rely on it, so #4626 leaves it."""
    result = _collapse(module_name, 0.0).get_collapse_minimum_thickness()
    assert result == pytest.approx(C_OD / _collapse_trials()[-1], rel=1e-12)
