# ABOUTME: Review of padeye_fea first-yield handling for the code_sensitivity report (#7108).
# ABOUTME: A curve that never reaches yield is reported as not established, not as yielding.
import json
from pathlib import Path

import pytest

from digitalmodel.code_sensitivity import code_sensitivity
from digitalmodel.code_sensitivity.padeye_fea import (
    IMPROVEMENTS, TANGENT_MPA, YIELD_MPA, first_yield_kn, report_parts,
)
from digitalmodel.code_sensitivity.report import render_report

ROOT = Path(__file__).resolve().parents[2]
FEA_DIR = ROOT / "docs/domains/lifting/padeye-fea"
N001 = "DNVGL-ST-N001 (2016-06)"
PADEYE = dict(gross_mass_t=40., plate_thickness_mm=50., pin_diameter_mm=80.,
              hole_diameter_mm=82., outer_radius_mm=100., yield_strength_mpa=355.)
YIELDS = "The plate yields locally at the hole below the design loads."


def _results_with_seqv(new_seqv):
    data = json.loads((FEA_DIR / "results.json").read_text(encoding="utf-8"))
    for run in data["plastic"]["runs"]:
        if run["yield_mpa"] == YIELD_MPA and run["tangent_mpa"] == TANGENT_MPA:
            for i, row in enumerate(run["curve"]):
                row[4] = new_seqv(i, row[4])
    return data


def _doc(data):
    result = code_sensitivity("lifting_padeye", PADEYE, N001)
    return render_report(result, revision="r4", improvements=IMPROVEMENTS, **report_parts(data, result, b"\x89PNG"))


def test_first_yield_refuses_a_yield_that_is_not_a_positive_number():
    rec = {"curve": [[0.0, 0.0, 0.0, 0.0, 0.0], [100.0, 0.1, 0.0, 0.0, 400.0]]}
    for bad in (float("nan"), 0.0, -355.0, True):
        with pytest.raises((TypeError, ValueError)):
            first_yield_kn(rec, bad)


def test_report_does_not_claim_yield_when_the_curve_stays_below_yield():
    doc = _doc(_results_with_seqv(lambda i, s: min(s, 300.0)))
    assert YIELDS not in doc
    assert "First yield at the hole is not established" in doc
    assert "300 MPa" in doc


def test_report_names_yield_at_the_first_recorded_load():
    doc = _doc(_results_with_seqv(lambda i, s: max(s, 400.0)))
    assert YIELDS not in doc
    assert "already at or above the yield of 355 MPa at the first recorded load" in doc
