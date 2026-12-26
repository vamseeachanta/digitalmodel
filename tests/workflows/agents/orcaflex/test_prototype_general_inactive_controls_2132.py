"""The prototype OrcaFlex agent's General file writes only active step keys (#2132).

Orcina, OrcaFlex online help (unversioned, accessed 2026-10-19), General data:
Implicit integration: the constant time step is read only when "Use variable
time step" is off, and the variable-step maximum only when it is on. The
prototype template under examples/ hard-codes the implicit time-domain method
and writes ``ImplicitConstantTimeStep``, so it also writes the constant-step
mode before the step and no variable-step maximum. This mirrors the packaged
agent template fixed in #8443.
"""

import importlib.util
from pathlib import Path

import yaml

_SCRIPT = (
    Path(__file__).resolve().parents[4]
    / "examples" / "prototypes" / "orcaflex-agent" / "generate_test.py"
)
_PARAMS = {
    "project_name": "p",
    "stage_duration_buildup": -10.0,
    "stage_duration_simulation": 100.0,
    "log_sample_interval": 0.1,
    "time_step": 0.05,
    "wave_type": "JONSWAP",
    "wave_direction": 0,
}


def _module():
    spec = importlib.util.spec_from_file_location("orcaflex_agent_proto", _SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def _render(tmp_path, template="01_general.yml.j2"):
    out = _module().generate_base_file(template, tmp_path / "out.yml", **_PARAMS)
    return out.read_text(encoding="utf-8")


def test_constant_step_mode_is_written_before_the_step(tmp_path):
    text = _render(tmp_path)
    data = yaml.safe_load(text)
    general = data["General"]
    keys = list(general)
    assert data["DynamicsSolutionMethod"] == "Implicit time domain"
    assert "  ImplicitUseVariableTimeStep: No\n" in text
    assert keys.index("ImplicitUseVariableTimeStep") < keys.index(
        "ImplicitConstantTimeStep"
    )
    # The caller's step, 0.05 s, is written unchanged.
    assert general["ImplicitConstantTimeStep"] == 0.05


def test_no_variable_step_maximum_under_constant_step(tmp_path):
    general = yaml.safe_load(_render(tmp_path))["General"]
    assert "ImplicitVariableMaxTimeStep" not in general
    # The log interval is not an implicit control and stays at 0.1 s.
    assert general["TargetLogSampleInterval"] == 0.1


def test_committed_sample_output_matches_the_template():
    sample = _SCRIPT.parent / "output" / "01_general.yml"
    general = yaml.safe_load(sample.read_text(encoding="utf-8"))["General"]
    assert general["ImplicitUseVariableTimeStep"] is False  # YAML "No"
    assert general["ImplicitConstantTimeStep"] == 0.1
    assert "ImplicitVariableMaxTimeStep" not in general
