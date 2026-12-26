# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Axis domains and the line-length guard of ``scr_cases.expand_matrix`` (#7374 read).

The domains are the catalogue schema's (``data/scr_configurations/schema.json``):
depth, wave height and period, current speed, line length finite and above 0;
hang-off angle 0 <= angle < 90 deg. Comparator for the cited length: the
semisub line is 10610 ft = 10610 x 0.3048 = 3233.928 m at 6560 ft =
1999.488 m depth and 7 deg (NIST SP 811 App. B, 1 ft = 0.3048 m exactly).
"""

import copy
import datetime
import math
from decimal import Decimal
from fractions import Fraction

import numpy as np
import pytest

from digitalmodel.data_systems import scr_cases
from digitalmodel.parametrics.case_spec import CaseSpecError, validate_case_spec

ROW = "a05-semisub-flexjoint"
CITED_LENGTH = 10610 * 0.3048  # 3233.928 m

BAD_NUMBERS = [
    float("nan"), float("inf"), -float("inf"), None, True, False, np.bool_(True),
    np.timedelta64(5, "s"), np.datetime64("2026-01-01"), datetime.timedelta(days=1),
    1 + 0j, np.complex128(1.0), "1500", "", np.ma.masked, Decimal("NaN"), [1.0],
]

NUMERIC_PATHS = [
    "environment.water_depth_m", "environment.wave.height_m", "environment.wave.period_s",
    "environment.current.reference_speed_m_per_s", "structure.line_length_m",
    "structure.hang_off_angle_from_vertical_deg", "line_types.0.outer_diameter_m",
    "soil.lateral_friction",
]


@pytest.mark.parametrize("path", NUMERIC_PATHS)
@pytest.mark.parametrize("value", BAD_NUMBERS, ids=repr)
def test_non_numbers_refused_on_every_numeric_path(path, value):
    with pytest.raises((ValueError, TypeError)):
        scr_cases.expand_matrix(ROW, {path: [value]})


@pytest.mark.parametrize(("path", "value"), [
    ("environment.water_depth_m", 0.0),
    ("environment.water_depth_m", -1.0),
    ("environment.wave.height_m", 0.0),
    ("environment.wave.period_s", -12.0),
    ("environment.current.reference_speed_m_per_s", 0.0),
    ("structure.line_length_m", 0.0),
    ("structure.hang_off_angle_from_vertical_deg", 90.0),
    ("structure.hang_off_angle_from_vertical_deg", 180.0),
    ("structure.hang_off_angle_from_vertical_deg", -1e-9),
    ("soil.lateral_friction", -0.1),
    ("line_types.0.poisson_ratio", 0.0),
    ("line_types.0.inner_diameter_m", 0.3),  # above the 9.125 in = 0.231775 m OD
    ("environment.wave.type", "Dean stream"),
    ("environment.current.profile", "  "),
])
def test_values_outside_the_catalogue_domain_refused(path, value):
    with pytest.raises(ValueError):
        scr_cases.expand_matrix(ROW, {path: [value]})


@pytest.mark.parametrize("angle", [0, 0.0, 7, 89.999999, np.float32(45.0), np.int16(12)])
def test_angle_domain_edges_accepted(angle):
    (case,) = scr_cases.expand_matrix(ROW, {"structure.hang_off_angle_from_vertical_deg": [angle]})
    validate_case_spec(case)
    assert case["structure"]["hang_off_angle_from_vertical_deg"] == float(angle)
    assert case["structure"]["line_length_m"] is None


@pytest.mark.parametrize("depth", [np.int64(1500), np.int32(1500), np.uint16(1500),
                                   np.float64(1500.0), Fraction(3000, 2), Decimal("1500")])
def test_numpy_and_exact_numbers_accepted_as_float(depth):
    (case,) = scr_cases.expand_matrix(ROW, {"environment.water_depth_m": [depth]})
    assert case["environment"]["water_depth_m"] == 1500.0
    assert type(case["parameters"]["environment.water_depth_m"]) is float
    assert case["structure"]["line_length_m"] is None


def test_python_numbers_kept_as_given():
    (case,) = scr_cases.expand_matrix(ROW, {"environment.water_depth_m": [1500]})
    assert type(case["parameters"]["environment.water_depth_m"]) is int


def test_section_axis_with_new_depth_clears_the_cited_length():
    env = scr_cases.base_case_spec(ROW)["environment"]
    env["water_depth_m"] = 1000.0
    (case,) = scr_cases.expand_matrix(ROW, {"environment": [env]})
    assert case["environment"]["water_depth_m"] == 1000.0
    assert case["structure"]["line_length_m"] is None
    assert "not established" in case["structure"]["line_length_note"]


def test_section_axis_with_new_angle_clears_the_cited_length():
    st = scr_cases.base_case_spec(ROW)["structure"]
    assert st["line_length_m"] == pytest.approx(CITED_LENGTH, rel=1e-12)
    st["hang_off_angle_from_vertical_deg"] = 12.0
    given = copy.deepcopy(st)
    (case,) = scr_cases.expand_matrix(ROW, {"structure": [st]})
    assert case["structure"]["hang_off_angle_from_vertical_deg"] == 12.0
    assert case["structure"]["line_length_m"] is None
    assert "not established" in case["structure"]["line_length_note"]
    assert st == given  # the caller's section is not changed
    assert case["parameters"]["structure"] == given


def test_explicit_length_axis_is_kept_with_a_depth_axis():
    (case,) = scr_cases.expand_matrix(ROW, {"environment.water_depth_m": [1500.0],
                                            "structure.line_length_m": [2500.0]})
    assert case["structure"]["line_length_m"] == 2500.0
    assert "line_length_note" not in case["structure"]


def test_wave_section_axis_keeps_the_cited_length():
    wave = {"type": "airy", "height_m": 7.62, "period_s": 12.0}
    (case,) = scr_cases.expand_matrix(ROW, {"environment.wave": [wave]})
    assert case["structure"]["line_length_m"] == pytest.approx(CITED_LENGTH, rel=1e-12)


@pytest.mark.parametrize(("section", "edit"), [
    ("environment", lambda env: env.pop("water_depth_m")),
    ("environment", lambda env: env["wave"].update(height_m=float("nan"))),
    ("environment", lambda env: env["current"].pop("reference_speed_m_per_s")),
    ("environment", lambda env: env.update(wave=None)),
    ("structure", lambda st: st.update(hang_off_angle_from_vertical_deg=90.0)),
    ("structure", lambda st: st.update(line_length_m=None)),
    ("soil", lambda so: so.update(normal_stiffness_n_per_m_per_m2=-5.0e6)),
])
def test_bad_or_missing_value_inside_a_section_refused(section, edit):
    value = scr_cases.base_case_spec(ROW)[section]
    edit(value)
    with pytest.raises((ValueError, TypeError)):
        scr_cases.expand_matrix(ROW, {section: [value]})


def test_line_type_axis_values_checked():
    lt = scr_cases.base_case_spec(ROW)["line_types"][0]
    for edit in ({"outer_diameter_m": float("nan")}, {"steel_mass_kg_per_m": -223.68},
                 {"inner_diameter_m": lt["outer_diameter_m"]}):
        with pytest.raises(ValueError):
            scr_cases.expand_matrix(ROW, {"line_types.0": [{**lt, **edit}]})
    with pytest.raises(ValueError):
        scr_cases.expand_matrix(ROW, {"line_types": [[]]})
    (case,) = scr_cases.expand_matrix(ROW, {"line_types": [[lt]]})
    assert case["line_types"][0]["outer_diameter_m"] == pytest.approx(9.125 * 0.0254)


@pytest.mark.parametrize("axes", [[("environment.water_depth_m", [1500.0])], None,
                                  {"environment.water_depth_m": "1500"},
                                  {"environment.water_depth_m": np.array([1500.0])}])
def test_malformed_axes_refused(axes):
    with pytest.raises(CaseSpecError):
        scr_cases.expand_matrix(ROW, axes)


def test_note_and_unchecked_paths_still_work():
    (case,) = scr_cases.expand_matrix(ROW, {"analysis.note": ["static only"]})
    assert case["analysis"]["note"] == "static only"
    assert case["structure"]["line_length_m"] == pytest.approx(CITED_LENGTH, rel=1e-12)
    assert math.isclose(CITED_LENGTH, 3233.928, rel_tol=1e-15)
