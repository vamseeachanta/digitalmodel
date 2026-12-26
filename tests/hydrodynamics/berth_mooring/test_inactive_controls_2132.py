"""The berth native model selects the step mode its written step needs (#2132).

Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data:
Implicit integration: the constant time step is read only when "Use variable
time step" is off. The generator writes ``ImplicitConstantTimeStep``, so it
also writes the mode, before the step, instead of relying on a model default.
"""

from pathlib import Path

import pytest

from digitalmodel.hydrodynamics.berth_mooring import load_spec, native_model

INPUT = (
    Path(__file__).resolve().parents[3]
    / "examples/domains/mooring/berth_mooring/inputs.yml"
)


@pytest.fixture
def spec():
    return load_spec(INPUT)


def test_constant_step_mode_is_written_before_the_step(spec):
    general = native_model(spec)["General"]
    keys = list(general)
    assert general["DynamicsSolutionMethod"] == "Implicit time domain"
    assert general["ImplicitUseVariableTimeStep"] == "No"
    assert keys.index("DynamicsSolutionMethod") < keys.index(
        "ImplicitUseVariableTimeStep"
    ) < keys.index("ImplicitConstantTimeStep")
    # Example input time_step_s = 0.1 s, written unchanged.
    assert general["ImplicitConstantTimeStep"] == 0.1


@pytest.mark.parametrize("step", [0.1 + 0.2, 15 * 0.02, 10])
def test_step_built_from_decimals_is_written_unchanged(spec, step):
    """0.1 + 0.2 = 0.30000000000000004 s; the generator does not round it."""
    spec["sampling"]["time_step_s"] = step
    general = native_model(spec)["General"]
    assert general["ImplicitUseVariableTimeStep"] == "No"
    assert general["ImplicitConstantTimeStep"] == step
    # Ramp ends one step, and starts two steps, before the first sample at 0 s.
    assert general["RampFinishTime"] == -step
    assert general["RampStartTime"] == -2 * step


@pytest.mark.parametrize(
    "bad", [float("nan"), float("inf"), 0, -0.1, True, None, "0.1", 1j]
)
def test_invalid_step_is_refused_before_any_key_is_written(spec, bad):
    spec["sampling"]["time_step_s"] = bad
    with pytest.raises((TypeError, ValueError)):
        native_model(spec)
