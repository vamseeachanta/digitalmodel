"""#2742 item 3: the riser DFF depends on the DNV-OS-F201 safety class.

DNV-OS-F201 (2010) Sec.5 design fatigue factors: Low 3.0, Normal 6.0, High 10.0,
so allowable damage 1/DFF = 0.333, 0.167, 0.100. With no class the High value
is returned and the citation note says so.
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.riser_database import getters


def _root() -> Path:
    return Path(__file__).resolve().parent.parent / "citations" / "fixtures"


@pytest.mark.parametrize("safety_class, dff, allowable", [
    ("low", 3.0, 0.3333333333),
    ("normal", 6.0, 0.1666666667),
    ("medium", 6.0, 0.1666666667),
    ("High", 10.0, 0.1),
])
def test_dff_per_safety_class(safety_class, dff, allowable):
    cv = getters.get_riser_dff(safety_class=safety_class, repo_root=_root())
    assert cv.value == dff
    assert 1.0 / cv.value == pytest.approx(allowable, rel=1e-9)
    assert "safety class" in cv.citation.note


def test_default_is_high_class_and_says_so():
    cv = getters.get_riser_dff(repo_root=_root())
    assert cv.value == 10.0 == getters.RISER_DFF_DEFAULT
    assert "High safety class (no safety_class given)" in cv.citation.note


def test_unknown_safety_class_raises():
    with pytest.raises(ValueError, match="safety_class 'extreme'"):
        getters.get_riser_dff(safety_class="extreme", repo_root=_root())


@pytest.mark.parametrize("bad", [0.0, -1.0, math.nan, math.inf, True, np.bool_(True), "1"])
def test_invalid_override_raises(bad):
    with pytest.raises(ValueError, match="positive finite"):
        getters.get_riser_dff(override=bad, repo_root=_root())


def test_override_note_cites_class_value():
    cv = getters.get_riser_dff(override=4.0, safety_class="normal", repo_root=_root())
    assert cv.value == 4.0
    assert "standard value 6.0 (Normal safety class)" in cv.citation.note
