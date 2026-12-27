"""The fatigue_apps Markdown documents have balanced fenced code blocks.

A two-backtick opener (``yaml) is not a fence in GitHub Markdown, so the next
fence opens a block that swallows the headings after it.
"""
import re
from pathlib import Path

import pytest

import digitalmodel.structural.fatigue_apps as fatigue_apps

DOCS = sorted(Path(fatigue_apps.__file__).parent.glob("*.md"))
FENCE = re.compile(r"^ {0,3}(`{3,}|~{3,})")
SHORT_OPENER = re.compile(r"^ {0,3}``[A-Za-z]")


@pytest.mark.parametrize("doc", DOCS, ids=[d.name for d in DOCS])
def test_code_fences_are_balanced(doc):
    lines = doc.read_text(encoding="utf-8").splitlines()
    short = [i + 1 for i, line in enumerate(lines) if SHORT_OPENER.match(line)]
    assert not short, f"two-backtick fence opener at lines {short}"
    fences = [i + 1 for i, line in enumerate(lines) if FENCE.match(line)]
    assert len(fences) % 2 == 0, f"unclosed fence; fence lines {fences}"


def test_sn_curve_example_is_a_yaml_block():
    doc = Path(fatigue_apps.__file__).parent / "INPUT_FILE_STRUCTURE.md"
    lines = doc.read_text(encoding="utf-8").splitlines()
    assert lines[lines.index("sn_curve:") - 1] == "```yaml"


def test_sn_curve_example_has_a_numeric_knee():
    import yaml

    doc = Path(fatigue_apps.__file__).parent / "INPUT_FILE_STRUCTURE.md"
    block = doc.read_text(encoding="utf-8").split("\n```yaml\nsn_curve:\n", 1)[1].split("```", 1)[0]
    example = yaml.safe_load("sn_curve:\n" + block)["sn_curve"]["parameters"]
    assert example["threshold_cycles"] == fatigue_apps.FatigueDamageCalculator.CURVES["ABS_E_AIR"].threshold


def test_readme_damage_example_for_one_cycle():
    doc = Path(fatigue_apps.__file__).parent / "README.md"
    block = doc.read_text(encoding="utf-8").split("### 2. Fatigue Damage Calculator", 1)[1]
    namespace = {}
    exec(block.split("```python", 1)[1].split("```", 1)[0], namespace)
    # ABS E in air, 100 MPa. One cycle consumes 100^3 / 1.04e12.
    assert namespace["damage"] == pytest.approx(1 / 1.04e6, rel=0.001)


def test_summary_writers_are_documented():
    doc = Path(fatigue_apps.__file__).parent / "README.md"
    summary = next(line for line in doc.read_text(encoding="utf-8").splitlines()
                   if line.startswith("- `configuration_summary.json`"))
    assert "command line" in summary and "integrated_processor.main" in summary


def test_wave_scaling_states_the_inertia_assumption():
    doc = Path(fatigue_apps.__file__).parent / "LOAD_SCALING_VALIDATION.md"
    wave = doc.read_text(encoding="utf-8").split("### 1.2 Wave Scaling", 1)[1].split("### 1.3", 1)[0]
    assert "inertia-dominated" in wave
