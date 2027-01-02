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
    "field,value",
    [("plate_thickness", True), ("web_height", np.bool_(True)), ("flange_thickness", True)],
)
def test_refuses_boolean_geometry(field, value):
    with pytest.raises((TypeError, ValueError)):
        if field == "plate_thickness":
            panel = replace(PANEL, plate_thickness=value)
        else:
            panel = replace(PANEL, stiffener=replace(TEE, **{field: value}))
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


# Follow-up to #6842 (after-merge read). Flange 3-2-A4/3.3.3: b_f/t_f <= 15, b_f the
# half width for a tee, the full width for an angle. 80 / 2 / 2.5 = 16; 80 / 5 = 16.


def test_report_names_the_flange_when_only_the_flange_fails():
    check = _check(as_built_flange_thickness=2.5)
    assert all(m.passes for m in check.modes) and not check.passes
    assert check.flange_ratio == 16.0
    line = render_report(check, title="t").splitlines()[2]
    assert line.startswith("**FAIL**: flange width-to-thickness b_f/t_f = 16.0 against 15 "
                           "(ABS 2024 3-2-A4/3.3.3)")
    assert "0.619" in line and "every buckling mode passes" in line


def test_zero_load_thin_flange_names_the_flange():
    line = render_report(_check(compression_mpa=0, shear_mpa=0, as_built_flange_thickness=2.5),
                         title="t").splitlines()[2]
    assert line.startswith("**FAIL**: flange width-to-thickness b_f/t_f = 16.0 against 15")


def test_report_names_both_when_a_mode_and_the_flange_fail():
    line = render_report(_check(compression_mpa=170, as_built_flange_thickness=2.5),
                         title="t").splitlines()[2]
    assert line.startswith("**FAIL**: governing mode plate compression, utilisation 1.053")
    assert "flange width-to-thickness b_f/t_f = 16.0 against 15 (ABS 2024 3-2-A4/3.3.3)" in line


def test_angle_flange_full_width_with_numpy_integer_thickness():
    angle = replace(PANEL, stiffener=replace(TEE, section_type="angle"))
    check = abs_panel_check(angle, STEEL_GRADE_A, compression_mpa=100, shear_mpa=50,
                            stress_ratio=0.5, as_built_flange_thickness=np.int64(5))
    assert check.flange_ratio == 16.0 and check.flange_complies is False
    assert "b_f/t_f = 16.0 against 15" in render_report(check, title="t").splitlines()[2]


def test_flange_ratio_just_above_the_limit_never_reads_as_15():
    # t = 40 / 15.000015: ratio 15.000015, outside the 1e-9 tolerance
    check = _check(as_built_flange_thickness=40 / 15.000015)
    line = render_report(check, title="t").splitlines()[2]
    assert line.startswith("**FAIL**: flange")
    assert "= 15.0 against" not in line and "= 15 against" not in line


def test_flatbar_flange_rule_not_applicable():
    flatbar = replace(PANEL, stiffener=StiffenerGeometry(100, 7, 0, 0, 720, "flatbar"))
    text = render_report(abs_panel_check(flatbar, STEEL_GRADE_A, compression_mpa=10,
                                         shear_mpa=0), title="t")
    assert "Flange width-to-thickness (3-2-A4/3.3.3): not applicable (flat bar)." in text
    assert "not established" not in text
    assert text.splitlines()[2].startswith("**PASS**: governing mode")


def test_tee_without_flange_thickness_says_so_in_the_verdict():
    line = render_report(_check(), title="t").splitlines()[2]
    assert line.startswith("**PASS** (flange check not established): governing mode")


def test_empty_modes_refused():
    from digitalmodel.structural.structural_analysis.abs_buckling_workflow import PanelCheck

    with pytest.raises(ValueError, match="modes"):
        PanelCheck(_check().buckling, (), None)


@pytest.mark.parametrize("bad", [float("nan"), np.float64("nan"), float("-inf"), -2.5])
def test_refuses_bad_flange_thickness(bad):
    with pytest.raises(ValueError):
        _check(as_built_flange_thickness=bad)


def test_decimal_and_numpy_geometry_give_the_float_result():
    from decimal import Decimal

    panel = replace(PANEL, plate_thickness=Decimal("10"),
                    stiffener=replace(TEE, web_height=Decimal("180"), spacing=np.int64(720)))
    material = replace(STEEL_GRADE_A, yield_strength=Decimal(str(STEEL_GRADE_A.yield_strength)))
    got = abs_panel_check(panel, material, compression_mpa=100, shear_mpa=50, stress_ratio=0.5)
    assert [m.utilisation for m in got.modes] == [m.utilisation for m in _check().modes]
