"""RAFT adapter against a stand-in for the ``raft`` package.

The stand-in has the methods and result names of openraft 2.0.4 that the adapter uses.
Its numbers are synthetic. These tests say nothing about RAFT's own results.
"""
import subprocess
import sys
from pathlib import Path
from types import SimpleNamespace

import numpy as np
import pytest

from digitalmodel.marine_ops.fowt_raft import run_raft

DESIGN = {"platform": {"members": []}, "cases": {"keys": ["wind_speed"], "data": [[8.0], [12.0]]}}
# Hz, in the order surge, sway, heave, roll, pitch, yaw.
FREQUENCIES = np.array([0.008, 0.01, 0.05, 0.04, 0.03125, 0.0125])
# Each column is a mode. Pitch comes with 5 m of surge per radian, roll with sway.
MODES = np.eye(6)
MODES[0, 4], MODES[1, 3] = 5.0, -5.0
MODES[4, 0], MODES[3, 1] = 0.002, -0.002


@pytest.fixture
def fake(monkeypatch):
    """Install a stand-in and return its settings and call log."""
    settings = SimpleNamespace(calls=[], frequencies=FREQUENCIES, modes=MODES, turbines=1,
                               motions=6, potential_flow=False, solves_per_case=1)

    class Model:
        def __init__(self, design):
            settings.calls.append("Model")
            design["settings"] = {}  # RAFT adds defaults to the design it is given
            self.design = design
            self.fowtList = [SimpleNamespace(
                nDOF=settings.motions, potMod=settings.potential_flow, potModMaster=0,
                calcBEM=self.calc_bem) for _ in range(settings.turbines)]
            self.results = {}

        def calc_bem(self, meshDir):
            assert Path(meshDir).is_dir()
            settings.calls.append("calcBEM")

        def analyzeUnloaded(self):
            settings.calls.append("analyzeUnloaded")
            self.results["properties"] = {"offset_unloaded": np.arange(6.0)}

        def solveEigen(self):
            settings.calls.append("solveEigen")
            return settings.frequencies, settings.modes

        def analyzeCases(self, meshDir):
            assert Path(meshDir).is_dir()
            settings.calls.append("analyzeCases")
            self.results["freq_rad"] = np.array([0.1, 0.2])
            self.results["mean_offsets"] = [
                np.full(6, 10.0 * case + solve)
                for case in range(len(self.design["cases"]["data"]))
                for solve in range(settings.solves_per_case)]

    monkeypatch.setitem(sys.modules, "raft", SimpleNamespace(Model=Model))
    return settings


def test_natural_periods_by_motion(fake):
    """0.008 Hz is 125 s. The surge in the pitch mode does not change its name."""
    result = run_raft(DESIGN)
    assert fake.calls == ["Model", "analyzeUnloaded", "solveEigen"]
    assert result.periods_s == pytest.approx({
        "surge": 125.0, "sway": 100.0, "heave": 20.0, "roll": 25.0, "pitch": 32.0, "yaw": 80.0})
    assert result.offset_unloaded == (0.0, 1.0, 2.0, 3.0, 4.0, 5.0)
    assert result.freq_rad is None and result.mean_offsets is None
    assert "settings" not in DESIGN


def test_periods_do_not_depend_on_mode_order(fake):
    expected = run_raft(DESIGN).periods_s
    order = [4, 2, 5, 0, 3, 1]
    fake.frequencies, fake.modes = FREQUENCIES[order], MODES[:, order]
    result = run_raft(DESIGN)
    assert result.periods_s == expected
    assert result.frequencies_hz == tuple(FREQUENCIES[order])


def test_unclear_modes_give_no_periods(fake):
    """Roll and pitch are both largest in mode 4, so neither period can be named."""
    fake.modes = MODES.copy()
    fake.modes[3, 4] = 2.0
    result = run_raft(DESIGN)
    assert result.periods_s is None
    assert result.frequencies_hz == tuple(FREQUENCIES)
    np.testing.assert_array_equal(result.mode_shapes, fake.modes)


def test_potential_flow_added_mass_comes_before_the_natural_periods(fake):
    fake.potential_flow = True
    run_raft(DESIGN)
    assert fake.calls == ["Model", "analyzeUnloaded", "calcBEM", "solveEigen"]


@pytest.mark.parametrize("solves,expected", [(1, [0.0, 10.0]), (2, [1.0, 11.0])])
def test_last_mean_offset_of_each_case(fake, solves, expected):
    """With second-order mean forces RAFT stores two positions; the last one holds them."""
    fake.solves_per_case = solves
    result = run_raft(DESIGN, cases=True)
    assert fake.calls[-1] == "analyzeCases"
    assert result.mean_offsets == tuple((value,) * 6 for value in expected)
    np.testing.assert_array_equal(result.freq_rad, [0.1, 0.2])


@pytest.mark.parametrize("value", [0.0, -0.01, np.nan, 0.01 + 0.001j])
def test_unusable_frequency_is_rejected(fake, value):
    fake.frequencies = np.array([value, *FREQUENCIES[1:]])
    with pytest.raises(ValueError, match="RAFT"):
        run_raft(DESIGN)


@pytest.mark.parametrize("change", [{"turbines": 2}, {"motions": 12}])
def test_only_one_rigid_turbine(fake, change):
    vars(fake).update(change)
    with pytest.raises(ValueError, match="one rigid turbine"):
        run_raft(DESIGN)


def test_design_must_be_a_mapping(fake):
    with pytest.raises(ValueError, match="mapping"):
        run_raft("design.yaml")


def test_missing_raft_names_the_version(monkeypatch):
    monkeypatch.setitem(sys.modules, "raft", None)
    with pytest.raises(ImportError, match=r"openraft==2\.0\.4"):
        run_raft(DESIGN)


def test_import_does_not_load_raft_or_pyplot():
    code = ("import sys, digitalmodel.marine_ops.fowt_raft\n"
            "assert not {'raft', 'matplotlib.pyplot'} & set(sys.modules)")
    done = subprocess.run([sys.executable, "-c", code], capture_output=True, text=True)
    assert done.returncode == 0, done.stderr


def test_empty_load_cases_refused_before_solver(fake):
    with pytest.raises(ValueError, match="cases"):
        run_raft({"cases": {"data": []}}, cases=True)
    assert "analyzeCases" not in fake.calls
