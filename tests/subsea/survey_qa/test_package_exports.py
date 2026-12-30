"""The package re-exports the beam-by-beam survey_qa functions, #2955."""

from pathlib import Path

import pytest

import digitalmodel.subsea.survey_qa as package
from digitalmodel.subsea.survey_qa import contours, overlap, swath, yaw_lines

EXPORTS = {
    contours: ("slope_samples",),
    overlap: ("OverlapResult", "grid_overlap"),
    swath: ("SwathLine", "estimate_roll_from_lines", "flat_roll_line"),
    yaw_lines: ("FeatureLine", "estimate_yaw_from_lines", "feature_x", "feature_yaw_line"),
}
PAGE = Path(__file__).resolve().parents[3] / "docs/domains/subsea/survey_qa/beam_by_beam_example.md"


@pytest.mark.parametrize("module, name", [(m, n) for m, names in EXPORTS.items() for n in names])
def test_package_exports_the_module_object(module, name):
    assert name in package.__all__
    assert getattr(package, name) is getattr(module, name)


def test_all_has_no_duplicates():
    assert len(package.__all__) == len(set(package.__all__))


def test_beam_by_beam_example_runs_as_written():
    section = PAGE.read_text(encoding="utf-8").split("## Beam-by-beam lines\n", 1)[1]
    code = section.split("```python\n", 1)[1].split("```", 1)[0]
    exec(compile(code, "beam_by_beam_example", "exec"), {})
