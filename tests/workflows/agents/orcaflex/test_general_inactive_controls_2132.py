"""The OrcaFlex agent's General file selects the step mode its step needs (#2132).

Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data:
Implicit integration: the constant time step is read only when "Use variable
time step" is off, and only under the implicit time-domain method. The
template writes ``ImplicitConstantTimeStep``, so it also writes the mode,
before the step, and writes neither key under another dynamics method.
"""

import pytest
import yaml

from digitalmodel.workflows.agents.orcaflex.generators.base_files import (
    BaseFileGenerator,
)


@pytest.fixture
def generator():
    return BaseFileGenerator("p", "crowley650_atb", 100.0)


def _general(path):
    return yaml.safe_load(path.read_text(encoding="utf-8"))["General"]


def test_constant_step_mode_is_written_before_the_step(generator, tmp_path):
    path = generator.generate_general(tmp_path)
    text = path.read_text(encoding="utf-8")
    assert "  ImplicitUseVariableTimeStep: No\n" in text
    general = _general(path)
    keys = list(general)
    assert general["DynamicsSolutionMethod"] == "Implicit time domain"
    assert keys.index("DynamicsSolutionMethod") < keys.index(
        "ImplicitUseVariableTimeStep"
    ) < keys.index("ImplicitConstantTimeStep")
    # Template step 0.1 s, unchanged.
    assert general["ImplicitConstantTimeStep"] == 0.1


@pytest.mark.parametrize("method", ["Explicit time domain", "Frequency domain"])
def test_no_implicit_step_keys_under_another_method(generator, tmp_path, method):
    path = generator._render_template(
        "01_general.yml.j2",
        tmp_path / "01_general.yml",
        dynamics_solution_method=method,
    )
    general = _general(path)
    assert general["DynamicsSolutionMethod"] == method
    assert "ImplicitUseVariableTimeStep" not in general
    assert "ImplicitConstantTimeStep" not in general
    # The log interval is not an implicit control and stays at 0.1 s.
    assert general["TargetLogSampleInterval"] == 0.1
