"""After-merge read of #6941: the 3-2-A4/7.1 minimum working compression and
the 3-2-A4/3.3.3 flange rule in the FE panel buckling map.

Source: ABS Rules for Building and Classing Marine Vessels 2023, Part 3:
3-2-A4/7.1 (p. 412) sigma_a = minimum 30/Q N/mm2, Q as in 3-2-1/5.3 (p. 61),
1.0 for ordinary strength steel; 3-2-A4/3.3.3 (p. 410) b_f/t_f <= 15, b_f half
the flange width of a tee, t_f as built. Panels are synthetic fixtures.

Hand values. Thin panel: 4 mm plate, 900 mm spacing, Grade A, ratio 1:
sigma_E = 0.9 * 4 * 206000 * (4/900)**2 = 14.648889 MPa, below 235/2, so
sigma_c = sigma_E and the plate-compression utilisation at sigma_a = 30 MPa is
30 / 14.648889 = 2.047937. Flange of a 200 x 6 tee: b_f/t_f = (200/2)/6 = 16.667.
"""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.structural.fe.panel_buckling import (
    ABS_MODES,
    PanelBucklingCriterion,
    PanelDefinition,
    assess_panel_buckling,
)
from digitalmodel.structural.structural_analysis.models import STEEL_GRADE_A
from digitalmodel.structural.structural_analysis.panel_buckling import (
    StiffenedPanelGeometry,
    StiffenerGeometry,
)

THIN = StiffenedPanelGeometry(3000, 4, StiffenerGeometry(180, 9, 80, 12, 900))
WIDE_FLANGE = StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 9, 200, 6, 720))
FLAT = StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 12, 0, 0, 720, "flatbar"))
CRITERIA = [PanelBucklingCriterion("P1", "ABS MVR", "Part 3, 3-2-A4/9.1", "2024")]


def _stress(**kw):
    row = {"panel": "P1", "sigma_x": 20.0, "sigma_y": 0.0, "tau": 0.0, "unit": "MPa"}
    row.update(kw)
    return row


def _run(definition, **kw):
    return assess_panel_buckling([_stress(**kw)], {"P1": definition}, CRITERIA)


def _rows(out):
    return {r["mode"]: r for r in out["rows"]}


# --- point 1: 3-2-A4/7.1 minimum working compression 30/Q ---------------------


@pytest.mark.parametrize("sigma_x", [20.0, 0.0, -0.0, -10.0, np.int64(5)])
def test_low_compression_or_tension_is_raised_to_30_over_q_and_fails(sigma_x):
    out = _run(PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=1.0,
                               as_built_flange_thickness=12), sigma_x=sigma_x)
    row = _rows(out)["plate compression"]
    assert row["working_mpa"] == 30.0
    assert row["utilisation"] == pytest.approx(30 / 14.648888889, rel=1e-9)
    assert row["utilisation"] == pytest.approx(2.047937, rel=1e-6)
    assert row["status"] == "FAIL"
    assert out["status"] == "FAIL"


def test_higher_strength_q_raises_the_floor():
    # H36: Q = 0.72, floor 30 / 0.72 = 41.667 MPa.
    out = _run(PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=0.72,
                               as_built_flange_thickness=12), sigma_x=-35.0)
    row = _rows(out)["stiffener column"]
    assert row["working_mpa"] == pytest.approx(41.666667, rel=1e-6)
    assert row["minimum_working_mpa"] == pytest.approx(30 / 0.72)


def test_compression_above_the_floor_is_unchanged():
    out = _run(PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=1.0,
                               as_built_flange_thickness=12), sigma_x=-45.0)
    assert _rows(out)["plate compression"]["working_mpa"] == 45.0


def test_without_q_compression_modes_are_not_evaluated_not_passed():
    out = _run(PanelDefinition(THIN, STEEL_GRADE_A, 1.0, as_built_flange_thickness=12))
    rows = _rows(out)
    for mode in ABS_MODES:
        expected = "PASS" if mode == "plate shear" else "NOT_EVALUATED"
        assert rows[mode]["status"] == expected, mode
    assert rows["plate compression"]["utilisation"] is None
    assert out["status"] == "NOT_EVALUATED"


def test_panel_without_criterion_reports_the_floored_working_stress():
    definition = PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=1.0)
    out = assess_panel_buckling([_stress()], {"P1": definition}, [])
    assert _rows(out)["plate compression"]["working_mpa"] == 30.0
    assert out["status"] == "NOT_EVALUATED"


# --- point 2: 3-2-A4/3.3.3 flange b_f/t_f <= 15 --------------------------------


def test_wide_thin_tee_flange_fails_3_3_3():
    out = _run(PanelDefinition(WIDE_FLANGE, STEEL_GRADE_A, 1.0, q_factor=1.0,
                               as_built_flange_thickness=6), sigma_x=-50.0)
    row = _rows(out)["stiffener flange"]
    assert row["mode_clause"] == "3-2-A4/3.3.3"
    assert row["value"] == pytest.approx(100 / 6)
    assert row["value"] == pytest.approx(16.667, abs=5e-4)
    assert row["utilisation"] == pytest.approx(16.667 / 15, abs=5e-4)
    assert row["status"] == "FAIL"
    assert out["status"] == "FAIL"


def test_flange_at_the_limit_passes():
    # b_f/t_f = (180/2)/6 = 15 exactly.
    geometry = StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 9, 180, 6, 720))
    out = _run(PanelDefinition(geometry, STEEL_GRADE_A, 1.0, q_factor=1.0,
                               as_built_flange_thickness=6), sigma_x=-50.0)
    row = _rows(out)["stiffener flange"]
    assert row["value"] == 15.0
    assert row["status"] == "PASS"


def test_angle_uses_the_whole_flange_width():
    # Angle 80 x 6: b_f/t_f = 80/6 = 13.333 <= 15; a tee of the same flange is 6.667.
    geometry = StiffenedPanelGeometry(3000, 10, StiffenerGeometry(180, 9, 80, 6, 720, "angle"))
    out = _run(PanelDefinition(geometry, STEEL_GRADE_A, 1.0, q_factor=1.0,
                               as_built_flange_thickness=6), sigma_x=-50.0)
    assert _rows(out)["stiffener flange"]["value"] == pytest.approx(80 / 6)


def test_tee_without_as_built_thickness_has_a_not_evaluated_flange_row():
    out = _run(PanelDefinition(WIDE_FLANGE, STEEL_GRADE_A, 1.0, q_factor=1.0),
               sigma_x=-50.0)
    assert _rows(out)["stiffener flange"]["status"] == "NOT_EVALUATED"
    assert out["status"] == "NOT_EVALUATED"


def test_flat_bar_has_no_flange_row():
    out = _run(PanelDefinition(FLAT, STEEL_GRADE_A, 1.0, q_factor=1.0), sigma_x=-50.0)
    assert "stiffener flange" not in _rows(out)


def test_flat_bar_with_a_flange_thickness_is_refused():
    with pytest.raises(ValueError, match="flat bar"):
        PanelDefinition(FLAT, STEEL_GRADE_A, 1.0, as_built_flange_thickness=6)


# --- input domain ---------------------------------------------------------------

BAD_SCALARS = [
    True, np.bool_(False), np.ma.masked, math.nan, math.inf, None, 1 + 0j,
    np.timedelta64(1), np.datetime64("2026-01-01"), "1.0", "abc",
]


@pytest.mark.parametrize("bad", BAD_SCALARS + [0.0, -0.5, 1.01])
def test_q_factor_outside_0_1_or_not_a_real_is_refused(bad):
    if bad is None:
        pytest.skip("None means Q is not given")
    with pytest.raises((ValueError, TypeError)):
        PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=bad)


@pytest.mark.parametrize("bad", BAD_SCALARS + [0.0, -6.0])
def test_as_built_flange_thickness_not_positive_real_is_refused(bad):
    if bad is None:
        pytest.skip("None means the thickness is not given")
    with pytest.raises((ValueError, TypeError)):
        PanelDefinition(THIN, STEEL_GRADE_A, 1.0, as_built_flange_thickness=bad)


@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_stress_ratio_not_a_real_in_0_1_is_refused(bad):
    with pytest.raises((ValueError, TypeError)):
        PanelDefinition(THIN, STEEL_GRADE_A, bad)


@pytest.mark.parametrize("key", ["sigma_x", "sigma_y", "tau"])
@pytest.mark.parametrize("bad", BAD_SCALARS)
def test_bad_stress_values_are_refused(key, bad):
    definition = PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=1.0)
    with pytest.raises((ValueError, TypeError)):
        _run(definition, **{key: bad})


@pytest.mark.parametrize("key", ["panel", "unit"])
@pytest.mark.parametrize("bad", [None, "", "  ", True, 3, "mpa"])
def test_malformed_panel_or_unit_text_is_refused(key, bad):
    if key == "panel" and bad == "mpa":
        pytest.skip("'mpa' is a valid panel id")
    definition = PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=1.0)
    with pytest.raises(ValueError):
        _run(definition, **{key: bad})


def test_numpy_integer_q_and_thickness_are_accepted():
    definition = PanelDefinition(WIDE_FLANGE, STEEL_GRADE_A, np.int64(1), q_factor=np.int64(1),
                                 as_built_flange_thickness=np.int32(6))
    assert definition.q_factor == 1.0
    assert _rows(_run(definition, sigma_x=-50.0))["stiffener flange"]["status"] == "FAIL"


@pytest.mark.parametrize("panels, criteria", [(None, CRITERIA), ({}, None), ([], CRITERIA)])
def test_none_or_non_mapping_tables_are_refused_clearly(panels, criteria):
    with pytest.raises(ValueError, match="must be"):
        assess_panel_buckling([_stress()], panels, criteria)


def test_definition_is_frozen_and_replace_revalidates():
    definition = PanelDefinition(THIN, STEEL_GRADE_A, 1.0, q_factor=1.0)
    with pytest.raises(ValueError):
        replace(definition, q_factor=1.5)


def test_module_cites_printed_abs_2023_pages():
    """Second read of #8335, round 2, point 1: printed page labels of the
    ABS MVR 2023 Part 3 PDF are p. 410 for 3-2-A4/3.3.3 and p. 412 for
    3-2-A4/7.1 (p. 409 is the torsion formulas, p. 411 is Table 2 and 5.1)."""
    import digitalmodel.structural.fe.panel_buckling as mod

    text = " ".join(mod.__doc__.split())
    assert "Part 3, pp. 61, 410 and 412" in text
