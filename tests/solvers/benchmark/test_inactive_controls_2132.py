"""The OrcaFlex benchmark leg selects the step mode its written step needs (#2132).

Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data:
Implicit integration: the constant time step is read only when "Use variable
time step" is off. The leg writes ``ImplicitConstantTimeStep``, so it also
writes the method and the mode, before the step, instead of relying on a model default.

OrcFxAPI is replaced by a recorder; no licensed solver runs. The fake stops
the leg at the first ``CreateObject`` call, after the General data is set.
"""

from __future__ import annotations

import sys
import types

import pytest

from digitalmodel.solvers.benchmark import cases, solvers


class _Stop(Exception):
    pass


class _Recorder:
    def __init__(self, log):
        object.__setattr__(self, "_log", log)

    def __setattr__(self, name, value):
        self._log.append((name, value))
        object.__setattr__(self, name, value)


@pytest.fixture
def general_log(monkeypatch):
    log = []

    class Model:
        def __init__(self, threadCount):
            self.threadCount = threadCount
            self.environment = _Recorder([])
            self.general = _Recorder(log)

        def CreateObject(self, *args):
            raise _Stop

    fake = types.ModuleType("OrcFxAPI")
    fake.Model = Model
    fake.otLine = object()
    monkeypatch.setitem(sys.modules, "OrcFxAPI", fake)
    return log


def _run(tmp_path):
    with pytest.raises(_Stop):
        solvers.run_orcaflex(tmp_path, 1)


def test_constant_step_mode_is_written_before_the_step(general_log, tmp_path):
    _run(tmp_path)
    keys = [name for name, _ in general_log]
    values = dict(general_log)
    assert values["DynamicsSolutionMethod"] == "Implicit time domain"
    assert values["ImplicitUseVariableTimeStep"] == "No"
    assert keys.index("DynamicsSolutionMethod") < keys.index(
        "ImplicitUseVariableTimeStep"
    ) < keys.index("ImplicitConstantTimeStep")
    # cases.ORCAFLEX time_step_s = 0.1 s, written unchanged.
    assert values["ImplicitConstantTimeStep"] == 0.1


def test_no_variable_step_control_is_written(general_log, tmp_path):
    """Under a constant step the variable-step maximum is inactive."""
    _run(tmp_path)
    assert "ImplicitVariableMaxTimeStep" not in dict(general_log)


@pytest.mark.parametrize("step", [0.1 + 0.2, 15 * 0.02])
def test_step_built_from_decimals_is_written_unchanged(
    general_log, tmp_path, monkeypatch, step
):
    """0.1 + 0.2 = 0.30000000000000004 s; the leg does not round it."""
    monkeypatch.setitem(cases.ORCAFLEX, "time_step_s", step)
    _run(tmp_path)
    values = dict(general_log)
    assert values["ImplicitUseVariableTimeStep"] == "No"
    assert values["ImplicitConstantTimeStep"] == step
