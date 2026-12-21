"""Exact-limit verdicts of the monopile sizing checks."""

import copy
import dataclasses as dc
import functools

import numpy as np
import pytest

from digitalmodel.wind_energy import monopile_checks as mc
from digitalmodel.wind_energy import waves
from digitalmodel.wind_energy.monopile import SupportInputs, size_monopile
from digitalmodel.wind_energy.workflow import load_config

from tests.common.limit_probe import Probe, assert_exact_limit

HS, TP = np.array([1.0, 1.5, 2.0]), np.array([6.0, 8.0, 10.0])
D, EMBED = 8.6, 35.0  # the first length that carries the lateral load; the soil ends there
_WAVE_NUMBER = functools.lru_cache(maxsize=None)(waves.wave_number)
_SOLVED: dict = {}
_SOLVE_PILE = mc.solve_pile


def _solve_pile(layers, *args):
    key = (id(layers),) + args
    if key not in _SOLVED:
        _SOLVED[key] = _SOLVE_PILE(layers, *args)
    return _SOLVED[key]


@pytest.fixture(autouse=True)
def _pure_functions_cached(monkeypatch):
    """Wave numbers and pile solutions are pure; repeated evaluations reuse them."""
    for module in (mc, waves):
        monkeypatch.setattr(module, "wave_number", _WAVE_NUMBER)
    monkeypatch.setattr(mc, "solve_pile", _solve_pile)


@functools.cache
def _case():
    cfg = load_config()
    checks = copy.deepcopy(cfg["cost_bases"]["foundation"]["foundation"]["checks"])
    checks["soil_layers"][-1]["bottom_m"] = EMBED
    structure = {"tp_mass_t": 100.0, **cfg["foundation"]["structure"]}
    inp = SupportInputs(34.0, 150.0, load_cases={"gust": (7663.0, 9.686, 16.654)}, **structure)
    levels = np.append(np.arange(-34.0, inp.interface_elevation_m, 1.0), inp.interface_elevation_m)
    loads = {k: mc.UnitWaveLoads(hs, tp, 34.0, levels, inp.cd, inp.cm)
             for k, (_, hs, tp) in inp.load_cases.items()}
    return checks, inp, levels, loads


@functools.cache
def _sea():
    return mc.SeaStates(HS, TP, None)


@functools.cache
def _sized():
    return _size_one()


def _size_one(inp_changes=None, **check_changes):
    checks, inp, levels, loads = _case()
    inp = dc.replace(inp, **(inp_changes or {}))
    chk = mc.check_inputs({**checks, **check_changes}, 25.0)
    return inp, chk, mc._size_one(inp, chk, D, loads, levels, _sea())


def _passes(inp_changes=None, **check_changes):
    return _size_one(inp_changes, **check_changes)[2]["passes"]


def _fatigue_passes(dff):
    inp, chk, result = _sized()
    chk = dc.replace(chk, fatigue=dc.replace(chk.fatigue, dff=dff))
    depth = result["lateral"]["max_moment_depth_m"]
    return mc._fatigue(inp, chk, D, result["_cans"], _sea(), depth)["passes"]


def _size_f_hi(rpm_min):
    inp = dc.replace(_case()[1], rotor_rpm_min=rpm_min, load_cases={"c": (2450.0, 11.307, 18.505)})
    try:
        return size_monopile(inp, [D])["passes"]
    except ValueError:
        return False


PROBES = [
    Probe("wind_energy.monopile", _size_f_hi, 5.0, 3.0, "size_monopile_f_hi"),
    Probe("wind_energy.monopile_checks", lambda x: _passes(rotation_limit_deg=x), 1.0, 0.1,
          "rotation"),
    Probe("wind_energy.monopile_checks", lambda x: _passes({"tp_mass_t": x}), 100.0, 1e4, "axial"),
    Probe("wind_energy.monopile_checks", lambda x: _passes({"rotor_rpm_min": x}), 5.0, 3.0, "f_hi"),
    Probe("wind_energy.monopile_checks", _fatigue_passes, 0.01, 3.0, "fatigue"),
]


@pytest.mark.parametrize("probe", PROBES, ids=lambda p: p.id)
def test_exact_limit(probe):
    assert_exact_limit(probe)
