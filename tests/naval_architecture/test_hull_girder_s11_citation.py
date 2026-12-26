"""IACS UR S11 citations name the current edition (Rev.10, Dec 2020).

Issue #6180: the code cited "Rev.7, 2010" clauses 2.2.1-2.2.2 while the codes
register lists UR S11 as 2020. Rev.10 keeps the same formulas at S11.2.2.1
(bending moment, Fig. 2), S11.2.2.2 (shear force, Figs. 3-4) and S11.3.1.1
(permissible bending stress 175/k). Valid inputs retain the same rule values.
"""
import inspect
import re
from pathlib import Path

import numpy as np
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
        (hgst.rule_block_coefficient, "S11.2.2.1"),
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
    # S11.3.1.1 at k = 1 and S11.2.2.1 at the start of the plateau.
    assert hgst.permissible_stress(235) == pytest.approx(175.0)
    assert hgst.MIN_RULE_BLOCK_COEFFICIENT == 0.60
    assert hgst.wave_coefficient(300.0) == pytest.approx(10.75)


def test_s11_edition_evidence():
    root = Path(__file__).resolve().parents[2]
    register = (root / "docs/domains/codes-register.md").read_text(encoding="utf-8")
    assert "the code cites Rev.7" not in register
    pack = Path(hgst.__file__).parent / "docs/agent-pack.md"
    entry = next(line for line in pack.read_text(encoding="utf-8").splitlines()
                 if "#6180" in line and "codes register entry" in line)
    for filename, evidence in (("hull_girder_strength.py", hgst.S11_EDITION),
                               ("codes-register.md", "| IACS UR S11 | 2020 |")):
        match = re.search(rf"\[([^\]]+/{re.escape(filename)}):L(\d+)-L(\d+)\]", entry)
        assert match, filename
        path, first, last = match.groups()
        lines = (root / path).read_text(encoding="utf-8").splitlines()
        assert evidence in "\n".join(lines[int(first) - 1:int(last)])


@pytest.mark.parametrize(("func", "args", "name"), [
    (hgst.wave_coefficient, (True,), "length_m"),
    (hgst.wave_coefficient, (1e308,), "length_m"),
    (hgst.rule_block_coefficient, (np.bool_(True),), "block_coefficient"),
    (hgst.bending_distribution_factor, (False,), "x_over_l"),
    (hgst.shear_distribution_factor_f1, (True, 0.8), "x_over_l"),
    (hgst.shear_distribution_factor_f2, (False, 0.8), "x_over_l"),
    (hgst.wave_bending_moment, (200, np.bool_(True), 0.8), "beam_m"),
    (hgst.wave_shear_force, (200, 32, 0.8, np.bool_(False)), "x_over_l"),
    (hgst.permissible_stress, (None,), "yield_mpa"),
    (hgs.rule_wave_loads, ([0, 200], True, 0.8), "beam_m"),
    (hgs.rule_wave_loads, ([0, 200], 32, 0.8, True), "length_m"),
    (hgs.rule_wave_loads, ([0, 200], 32, 0.8, "200"), "length_m"),
    (hgs.rule_wave_loads, ([0, True, 200], 32, 0.8), "stations"),
    (hgs.rule_wave_loads, ([0, "100", 200], 32, 0.8), "stations"),
    (hgs.rule_wave_loads, ([-1e308, 1e308], 32, 0.8, 200), "span"),
    (hgs.rule_wave_loads, ([0, 0], 32, 0.8, 200), "span"),
    (hgst.wave_bending_moment, (200, 1e308, 0.8), "beam_m"),
    (hgst.wave_shear_force, (200, 1e308, 0.8, 0), "beam_m"),
    (hgs.rule_wave_loads, ([0, 100, 200], 1e308, 0.8), "beam_m"),
])
def test_invalid_s11_input_names_argument(func, args, name):
    with pytest.raises(ValueError, match=name):
        func(*args)


@pytest.mark.parametrize("flag", [None, "", 0, float("nan")])
def test_rule_length_switch_requires_boolean(flag):
    with pytest.raises(ValueError, match="require_rule_length"):
        hgst.wave_bending_moment(80, 32, 0.8, require_rule_length=flag)


@pytest.mark.parametrize("bad", [[0, True], [0, "1"], [0, None], []])
def test_station_check_refuses_non_numeric_or_missing_loads(bad):
    with pytest.raises(ValueError, match="w_per_m"):
        hgs._check_stations([0, 200], w_per_m=bad)


def test_s11_screening_references():
    root = Path(__file__).resolve().parents[2]
    for path in ("docs/domains/ship-design/hull-girder-strength-screening.md",
                 "src/digitalmodel/hull_girder_screening/docs/agent-pack.md"):
        text = (root / path).read_text(encoding="utf-8")
        assert "Rev.7" not in text
        for locator in ("Rev.10", "S11.2.2.1", "S11.2.2.2", "S11.3.1.1"):
            assert locator in text


def test_shear_at_forward_end_is_zero():
    assert hgst.wave_shear_force(200, 32, 0.8, 1).negative_kn == 0


@pytest.mark.parametrize(("func", "args"), [
    (hgst.wave_shear_force, (200, 1.8e305, 1, 0.8)),
    (hgs.rule_wave_loads, ([0, 0.8, 1], 6.3e307, 1)),
])
def test_shear_overflow_after_distribution(func, args):
    # At Cb = 1 and x/L = 0.8, F2 = 1.73/1.70 takes a finite base past float max.
    with pytest.raises(ValueError, match="beam_m"):
        func(*args)
