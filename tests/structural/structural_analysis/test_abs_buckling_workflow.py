"""ABS (July 2024) 3-2-A4/9.1 workflow check on the generic panels of
test_abs_panel_buckling.py (gradient-tee: Grade A, psi = 0.5).

Expected utilisations are the working stress divided by the allowable stress
pinned there (sigma_c, tau_c, sigma_c/1.1 for the longitudinal), worked by hand:
100/161.468793, 50/112.576708, 100/201.005212, 100/(212.741240/1.1), 100/227.945197.
"""

from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.structural.structural_analysis.abs_buckling_workflow import (
    abs_panel_check,
    render_report,
)
from digitalmodel.structural.structural_analysis.models import STEEL_GRADE_A
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

TEE = StiffenerGeometry(180, 9, 80, 12, 720)
PANEL = StiffenedPanelGeometry(3000, 10, TEE)


def _check(**kw):
    args = {"compression_mpa": 100, "shear_mpa": 50, "stress_ratio": 0.5}
    args.update(kw)
    return abs_panel_check(PANEL, STEEL_GRADE_A, **args)


def test_utilisations_match_hand_division():
    result = _check(as_built_flange_thickness=12)
    got = {m.mode: m.utilisation for m in result.modes}
    assert got == pytest.approx(
        {
            "plate compression": 0.619314718,
            "plate shear": 0.444141607,
            "stiffener column": 0.497499537,
            "stiffener torsion": 0.517060068,
            "stiffener web": 0.438701939,
        },
        rel=1e-8,
    )
    assert result.governing.mode == "plate compression"
    assert result.flange_complies is True
    assert result.passes


def test_overstress_fails_and_flange_is_optional():
    result = _check(compression_mpa=170)
    assert not result.passes
    assert result.governing.utilisation == pytest.approx(170 / 161.468793)
    assert result.flange_complies is None
    # 80 / 2 / 2.5 = 16 > 15 (3-2-A4/3.3.3)
    assert not _check(as_built_flange_thickness=2.5).passes


def test_numpy_scalars_and_zero_load():
    result = _check(compression_mpa=np.int32(100), shear_mpa=np.float32(50))
    assert result.governing.utilisation == pytest.approx(0.619314718)
    unloaded = _check(compression_mpa=0, shear_mpa=0)
    assert unloaded.passes and unloaded.governing.utilisation == 0


@pytest.mark.parametrize(
    "kw",
    [
        {"compression_mpa": float("nan")},
        {"compression_mpa": -1},
        {"compression_mpa": True},
        {"compression_mpa": None},
        {"compression_mpa": "100"},
        {"compression_mpa": 1 + 0j},
        {"shear_mpa": float("inf")},
        {"shear_mpa": np.bool_(True)},
        {"stress_ratio": 1.5},
        {"stress_ratio": float("nan")},
        {"as_built_flange_thickness": 0},
        {"as_built_flange_thickness": True},
    ],
)
def test_refuses_bad_loads(kw):
    with pytest.raises((TypeError, ValueError)):
        _check(**kw)


@pytest.mark.parametrize(
    "panel",
    [
        replace(PANEL, plate_thickness=True),
        replace(PANEL, stiffener=replace(TEE, web_height=np.bool_(True))),
        replace(PANEL, stiffener=replace(TEE, flange_thickness=True)),
    ],
)
def test_refuses_boolean_geometry(panel):
    with pytest.raises((TypeError, ValueError)):
        abs_panel_check(panel, STEEL_GRADE_A, compression_mpa=100, shear_mpa=0)


def test_refuses_boolean_material():
    with pytest.raises(TypeError):
        abs_panel_check(
            PANEL, replace(STEEL_GRADE_A, youngs_modulus=True), compression_mpa=1, shear_mpa=0
        )


def test_flange_check_needs_a_flange():
    flatbar = replace(PANEL, stiffener=StiffenerGeometry(100, 7, 0, 0, 720, "flatbar"))
    with pytest.raises(ValueError, match="tee or angle"):
        abs_panel_check(
            flatbar, STEEL_GRADE_A, compression_mpa=10, shear_mpa=0,
            as_built_flange_thickness=5,
        )


def test_report_leads_with_verdict_and_cites_clauses():
    text = render_report(_check(compression_mpa=170), title="Synthetic deck panel")
    lines = text.splitlines()
    assert lines[0] == "# Synthetic deck panel"
    assert lines[2].startswith("**FAIL**")
    assert "plate compression" in lines[2] and "1.053" in lines[2]
    for clause in ("3-2-A4/3.1.1", "3-2-A4/3.1.2", "3-2-A4/3.3.1", "3-2-A4/3.3.2",
                   "3-2-A4/3.3.3", "3-2-A4/9.1"):
        assert clause in text
    assert "Screening result" in text
