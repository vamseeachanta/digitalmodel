"""UFC 4-152-01 Figs. 5-3/5-4 overlap: table rows and the which-figure-is-higher text.

The digitized readings below are copied from the comment above
``UFC_VELOCITY_FT_S`` in ``fender_design.py``. They are assumed readings of
the figures (not re-read against the UFC PDF here). This test pins only the
arithmetic built on them: every overlap row is the class-wise larger of the two
figures, and the comparison stated in the comment and the fender guides holds.
"""

from __future__ import annotations

from pathlib import Path

from digitalmodel.hydrodynamics import fender_design as fd

LT = (5_000, 6_000, 8_000, 10_000, 15_000, 20_000)
CLASSES = ("sheltered", "moderate", "exposed")
FIG_5_3 = {
    "sheltered": (0.36, 0.34, 0.31, 0.28, 0.25, 0.24),
    "moderate": (0.73, 0.70, 0.63, 0.57, 0.48, 0.45),
    "exposed": (0.99, 0.94, 0.87, 0.83, 0.76, 0.72),
}
FIG_5_4 = {
    "sheltered": (0.35, 0.34, 0.33, 0.31, 0.28, 0.25),
    "moderate": (0.66, 0.63, 0.59, 0.55, 0.49, 0.45),
    "exposed": (0.99, 0.95, 0.88, 0.83, 0.74, 0.69),
}
# What the text states, as (class, LT) sets; every other overlap point is equal.
STATED_5_3_HIGHER = {
    ("moderate", 5_000), ("moderate", 6_000), ("moderate", 8_000), ("moderate", 10_000),
    ("sheltered", 5_000),
    ("exposed", 15_000), ("exposed", 20_000),
}
STATED_5_4_HIGHER = {
    ("sheltered", 8_000), ("sheltered", 10_000), ("sheltered", 15_000), ("sheltered", 20_000),
    ("moderate", 15_000),
    ("exposed", 6_000), ("exposed", 8_000),
}

ROOT = Path(__file__).resolve().parents[3]
GUIDES = (
    "examples/hydrodynamics/fender_design/report_template.md",
    "docs/reports/modules/fender_design/fender-design-generic.md",
    "docs/reports/modules/fender_design/fender-design-generic.html",
)


def _compare():
    higher_53, higher_54 = set(), set()
    for c in CLASSES:
        for i, lt in enumerate(LT):
            d = round(FIG_5_3[c][i] - FIG_5_4[c][i], 2)
            if d > 0:
                higher_53.add((c, lt))
            elif d < 0:
                higher_54.add((c, lt))
    return higher_53, higher_54


def test_overlap_rows_are_classwise_maximum():
    rows = {r[0]: r[1:] for r in fd.UFC_VELOCITY_FT_S}
    for i, lt in enumerate(LT):
        expected = tuple(max(FIG_5_3[c][i], FIG_5_4[c][i]) for c in CLASSES)
        assert rows[lt] == expected, lt


def test_stated_higher_figure_matches_readings():
    higher_53, higher_54 = _compare()
    assert higher_53 == STATED_5_3_HIGHER
    assert higher_54 == STATED_5_4_HIGHER
    # largest Fig. 5-3 lead is the moderate class at 5,000 LT, 0.07 ft/s
    assert round(FIG_5_3["moderate"][0] - FIG_5_4["moderate"][0], 2) == 0.07


def test_text_states_every_case_and_marks_readings_assumed():
    src = Path(fd.__file__).read_text(encoding="utf-8")
    flat = " ".join(src.split())
    assert "the sheltered class at 5,000 LT and the exposed class from 15,000 LT" in flat.replace("#: ", "")
    assert "The readings are assumed" in src
    for rel in GUIDES:
        text = " ".join((ROOT / rel).read_text(encoding="utf-8").split())
        assert "for the sheltered class at 5,000 LT and for the exposed class from 15,000 LT" in text, rel
        assert "readings are assumed" in text, rel
