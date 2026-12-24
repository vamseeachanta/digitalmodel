"""IACS UR S11 citations name the current edition (Rev.10, Dec 2020).

Issue #6180: the code cited "Rev.7, 2010" clauses 2.2.1-2.2.2 while the codes
register lists UR S11 as 2020. Rev.10 keeps the same formulas at S11.2.2.1
(bending moment, Fig. 2), S11.2.2.2 (shear force, Figs. 3-4) and S11.3.1.1
(permissible bending stress 175/k). Only labels change; no numbers.
"""
import inspect

import pytest

from digitalmodel.naval_architecture import hull_girder_screening as hgs
from digitalmodel.naval_architecture import hull_girder_strength as hgst


@pytest.mark.parametrize("module", [hgst, hgs])
def test_no_superseded_rev7_citation(module):
    source = inspect.getsource(module)
    assert "Rev.7" not in source


def test_edition_constant():
    assert hgst.S11_EDITION == "IACS UR S11 Rev.10 (Dec 2020)"


@pytest.mark.parametrize(
    ("func", "locator"),
    [
        (hgst.wave_coefficient, "S11.2.2.1"),
        (hgst.bending_distribution_factor, "S11.2.2.1, Fig. 2"),
        (hgst.wave_bending_moment, "S11.2.2.1"),
        (hgst.shear_distribution_factor_f1, "S11.2.2.2, Fig. 3"),
        (hgst.shear_distribution_factor_f2, "S11.2.2.2, Fig. 4"),
        (hgst.wave_shear_force, "S11.2.2.2"),
        (hgst.permissible_stress, "S11.3.1.1"),
        (hgs.rule_wave_loads, "S11.2.2.1"),
    ],
)
def test_docstring_cites_rev10_clause(func, locator):
    doc = inspect.getdoc(func)
    assert "Rev.10" in doc
    assert locator in doc


def test_numbers_unchanged():
    # Labels only: the pinned rule values must not move.
    assert hgst.permissible_stress(235) == pytest.approx(175.0)
    assert hgst.MIN_RULE_BLOCK_COEFFICIENT == 0.60
    assert hgst.wave_coefficient(300.0) == pytest.approx(10.75)
