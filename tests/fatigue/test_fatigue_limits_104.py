"""Local plate stress basis and lossless load history checks."""

import json
import math

import numpy as np
import pytest
from openpyxl import load_workbook

from digitalmodel.fatigue._deterministic import deterministic_log10, deterministic_power
from digitalmodel.fatigue._scf_details import (
    scf_butt_weld_misalignment, scf_circumferential_groove,
    scf_cruciform_joint_c203, scf_fillet_weld_toe, scf_shoulder_fillet,
)
from digitalmodel.fatigue.assessment import AssessmentInput, assess_fatigue
from digitalmodel.fatigue.assessment_export import _write_excel


@pytest.mark.parametrize("t", [20, np.int16(40)])
def test_equal_stiffness(t):
    # DNV-RP-C203 (October 2011), Eq. (3.1.3). Each plate carries one quarter of the eccentric moment.
    assert scf_cruciform_joint_c203((t,) * 4, (1000,) * 4, 1, t / 5) == 1.3


def block(**case):
    return AssessmentInput(block_years=1, design_years=2, load_cases=[dict(name="case", **case)])


@pytest.mark.parametrize("value", [np.bool_(False), np.complex128(100j)])
def test_invalid_range(value):
    with pytest.raises(ValueError):
        block(kind="histogram", stress_ranges_mpa=[value], cycle_counts=[1000000])


@pytest.mark.parametrize("unordered", [set, frozenset])
def test_order(unordered):
    with pytest.raises(ValueError):
        block(kind="histogram", stress_ranges_mpa=unordered([100, 50]), cycle_counts=[1000000, 1])
    with pytest.raises(ValueError):
        block(kind="history", stress_history_mpa=unordered([0, 50, 100]))


@pytest.mark.parametrize("func,args", [
    (scf_butt_weld_misalignment, (20, 20, 2, True)),
    (scf_cruciform_joint_c203, ((20,) * 4, (1000,) * 4, True, 4)),
    (scf_cruciform_joint_c203, ((20,) * 4, (1000,) * 4, 2.0, 4)),
    (scf_shoulder_fillet, (50, 40, True)),
    (scf_fillet_weld_toe, (20, -45, 1)), (scf_fillet_weld_toe, (math.nan, 45, 1)),
    (scf_circumferential_groove, (50, 40, math.inf)),
    (scf_circumferential_groove, (50, 40, math.nan)),
])
def test_geometry(func, args):
    with pytest.raises(ValueError):
        func(*args)


def test_history_readback(tmp_path):
    samples = [0, 100.123456789] * 2000 + [0]
    inp = block(kind="history", stress_history_mpa=samples)
    path = tmp_path / "history.xlsx"
    _write_excel(path, assess_fatigue(inp), inp)
    book = load_workbook(path, read_only=True)
    parts = [value for key, value in book["Input"].values if key.startswith("load_cases")]
    assert len(parts) > 1
    echo = "".join(parts)
    book.close()
    assert json.loads(echo)[0]["stress_history_mpa"] == samples


@pytest.mark.parametrize("func,args", [
    (deterministic_power, (100, False)), (deterministic_power, (False, 3)),
    (deterministic_log10, (True,)),
])
def test_boolean_operand(func, args):
    with pytest.raises((TypeError, ValueError)):
        func(*args)
