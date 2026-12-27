"""VonMises_Pipe burst and thickness searches recompute the pressure thrust (#4277).

Closed-end equilibrium gives T_wall = T_eff + P_i*A_i - P_o*A_o. The searches vary
the internal pressure (burst) or the wall thickness, so the wall tension must be
evaluated for each trial; a supplied axial force stays fixed.

Hand case (reviewer's input): OD 8.5 in, bore 8 in (t = 0.25 in), P_o = 0, T_eff = 0,
no bending. Per unit internal pressure:
  radial  -D_i/(D_o + D_i)       = -8/16.5    = -0.484848
  hoop     D_o/(2t) - 1          = 8.5/0.5 - 1 = 16
  axial    D_i^2/(D_o^2 - D_i^2) = 64/8.25    =  7.757576
von Mises = sqrt(((r-h)^2 + (h-a)^2 + (a-r)^2)/2) = 14.27630 per psi. Every term is
linear in P_i, so the burst pressure at the limit 0.8 x 52,000 psi = 41,600 psi is
41,600 / 14.27630 = 2,913.92 psi whatever the search starts from.
"""

import importlib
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
D_O, D_I = 8.5, 8.0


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


def _pipe(module_name, p_i, effective_tension=0.0, axial_force=None):
    cfg = _Cfg({
        "Outer_Pipe": {"Geometry": {"Nominal_OD": D_O, "Nominal_ID": D_I,
                                    "Design_WT": (D_O - D_I) / 2}},
        "Design": [{
            "InternalPressure": {"Outer_Pipe": p_i},
            "ExternalPressure": {"Outer_Pipe": 0.0},
            "BendingMoment": 0,
            "EffectiveTension": effective_tension,
            "AxialForce": axial_force,
            "allowable_stress_to_yield_ratio": RATIO,
        }],
    })
    cls = importlib.import_module(module_name).VonMises_Pipe
    vm = cls.__new__(cls)
    vm.cfg = cfg
    vm.init_calculate_required_properties("Outer_Pipe", 0)
    return vm


def _von_mises_per_psi(d_o, d_i):
    t = (d_o - d_i) / 2
    r = -d_i / (d_o + d_i)
    h = d_o / (2 * t) - 1
    a = d_i**2 / (d_o**2 - d_i**2)
    return math.sqrt(((r - h) ** 2 + (h - a) ** 2 + (a - r) ** 2) / 2)


def test_hand_coefficient():
    assert _von_mises_per_psi(D_O, D_I) == pytest.approx(14.27630, abs=5e-6)
    assert RATIO * SMYS / _von_mises_per_psi(D_O, D_I) == pytest.approx(2913.92, abs=0.01)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("start_psi", [2000.0, 2500.0])
def test_burst_search_is_start_independent(legacy_chain, module_name, start_psi):
    burst = _pipe(module_name, start_psi).get_burst_pressure()
    expected = RATIO * SMYS / _von_mises_per_psi(D_O, D_I)
    assert burst == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("nominal_id", [8.0, 6.5])
def test_thickness_search_recomputes_bore_thrust(legacy_chain, module_name, nominal_id):
    # The search interpolates stress over 29 trial walls, t0/8 + (2*t0 - t0/8)*k/30.
    # Hand stress at each trial uses that trial's bore for the pressure thrust; a
    # thrust frozen at the nominal bore gives a different interpolated wall.
    p_i = 2500.0
    vm = _pipe(module_name, p_i)
    t0 = (D_O - nominal_id) / 2
    vm.cfg["Outer_Pipe"]["Geometry"].update(Nominal_ID=nominal_id, Design_WT=t0)
    vm.init_calculate_required_properties("Outer_Pipe", 0)
    walls = [t0 / 8 + (2 * t0 - t0 / 8) / 30 * k for k in range(1, 30)]
    stresses = [p_i * _von_mises_per_psi(D_O, D_O - 2 * t) for t in walls]
    expected = float(np.interp(RATIO * SMYS, stresses[::-1], walls[::-1]))
    assert walls[0] < expected < walls[-1]
    assert vm.get_burst_minimum_thickness() == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("module_name", MODULES)
def test_supplied_axial_force_stays_fixed(legacy_chain, module_name):
    vm = _pipe(module_name, 2000.0, effective_tension=None, axial_force=100.0)
    fixed = vm.T
    vm.P_i = 3000.0
    assert vm._wall_tension() == fixed


@pytest.mark.parametrize("module_name", MODULES[1:])
@pytest.mark.parametrize("start_psi", [500, 8500])
def test_pressure_outside_original_grid(legacy_chain, module_name, start_psi):
    vm = _pipe(module_name, start_psi)
    assert vm.get_burst_pressure() == pytest.approx(2913.92, abs=.01)
    assert vm.P_i == start_psi
