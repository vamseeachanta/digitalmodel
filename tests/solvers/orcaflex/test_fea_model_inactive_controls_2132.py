"""The FEA-model OrcaFlex General section writes only active timestep controls (#2132).

Basis: Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General
data: Dynamics; General data: Implicit integration, "Use variable time step"
and "Time step / maximum time step" (the basis of the modular generic builder,
test_general_control_modes.py). No OrcaFlex licence; dictionaries only.
Expected values are the supplied inputs or the module defaults, unconverted.
"""

from __future__ import annotations

import pytest

from digitalmodel.solvers.fea_model.general_components import General

KEYS = ("DynamicsSolutionMethod", "ImplicitUseVariableTimeStep", "ImplicitConstantTimeStep")


def _general(cfg: dict) -> dict:
    return General(cfg).getGeneralOrcaFlexSetUp()["General"]


def _dynamics(general: dict) -> dict:
    return {key: general[key] for key in KEYS if key in general}


def test_constant_implicit_step_is_written_with_its_mode():
    """Default 0.25 s, user 0.1 s: ImplicitConstantTimeStep = 0.1 under 'No'."""
    assert _dynamics(_general({})) == {
        "DynamicsSolutionMethod": "Implicit time domain",
        "ImplicitUseVariableTimeStep": "No",
        "ImplicitConstantTimeStep": 0.25,
    }
    general = _general({"ImplicitConstantTimeStep": 0.1})
    assert general["ImplicitConstantTimeStep"] == 0.1
    assert list(general).index("ImplicitUseVariableTimeStep") < list(general).index(
        "ImplicitConstantTimeStep"
    )


@pytest.mark.parametrize("variable", ["Yes", True])
def test_variable_step_omits_the_constant_step(variable):
    """Main wrote the inactive default ImplicitConstantTimeStep = 0.25 s here."""
    general = _general({"ImplicitUseVariableTimeStep": variable})
    assert _dynamics(general) == {
        "DynamicsSolutionMethod": "Implicit time domain",
        "ImplicitUseVariableTimeStep": variable,
    }
    assert general["StageDuration"] == [10, 600]
    assert general["TargetLogSampleInterval"] == 0.1


@pytest.mark.parametrize("method", ["Explicit time domain", "Frequency domain"])
def test_non_implicit_method_omits_implicit_controls(method):
    """Main wrote ImplicitUseVariableTimeStep 'No' and 0.25 s under this method."""
    general = _general({"DynamicsSolutionMethod": method})
    assert _dynamics(general) == {"DynamicsSolutionMethod": method}
    assert general["StageDuration"] == [10, 600]


@pytest.mark.parametrize("cfg, named", [
    ({"ImplicitUseVariableTimeStep": "Yes", "ImplicitConstantTimeStep": 0.1},
     "ImplicitConstantTimeStep"),
    ({"DynamicsSolutionMethod": "Explicit time domain", "ImplicitConstantTimeStep": 0.1},
     "ImplicitConstantTimeStep"),
    ({"DynamicsSolutionMethod": "Frequency domain", "ImplicitUseVariableTimeStep": "No"},
     "ImplicitUseVariableTimeStep"),
])
def test_user_control_ignored_by_the_mode_is_refused(cfg, named):
    with pytest.raises(ValueError, match=rf"General {named} would have no effect"):
        _general(cfg)


@pytest.mark.parametrize("cfg, message", [
    ({"DynamicsSolutionMethod": "Implicit"}, "DynamicsSolutionMethod 'Implicit'"),
    ({"ImplicitUseVariableTimeStep": "Maybe"}, "ImplicitUseVariableTimeStep must be"),
])
def test_unknown_mode_values_are_refused(cfg, message):
    with pytest.raises(ValueError, match=message):
        _general(cfg)
