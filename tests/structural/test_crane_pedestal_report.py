"""W2 combined pedestal report on the synthetic sample (#6733, W2 step 4).

Sample: Do = 2.0 m, t = 0.03 m; N = -2.0e6 N (deadweight, compression),
M = 8.0e6 N m, V = 5.0e5 N, T = 1.0e6 N m; allowables 180 MPa (shell),
800 kN and 400 kN (bolt), 120 MPa (deck shear); 24 bolts on Db = 2.2 m;
insert plate 0.04 m. Worked by hand:
  shell: Ro = 1.0, Ri = 0.97, A = pi x 0.0591 = 0.1856681 m2,
    I = pi/4 x (1 - 0.88529281) = 0.0900908 m4; sa = 10.772 MPa,
    sb = 88.799 MPa, k = 1.99969, tv = 5.385 MPa, tt = 5.550 MPa,
    svm = sqrt(99.571^2 + 3 x 10.935^2) = 101.357 MPa, UC = 0.563
  bolts: Ft = 3.2e7 / 52.8 - 2.0e6 / 24 = 606060.6 - 83333.3 = 522727.3 N,
    UC 0.653; Fv = 20833.3 + 37878.8 = 58712.1 N, UC 0.147;
    interaction 0.65341^2 + 0.14678^2 = 0.448
  deck: as test_crane_pedestal_deck.py, tau = 72.060 MPa, UC 0.601
"""
import datetime
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.structural.crane_pedestal_report import (
    SAMPLE_INPUTS,
    pedestal_report,
    sample_report,
)

SAMPLE = Path(__file__).parents[2] / "docs/domains/structural/w2-crane-pedestal-sample-report.md"


def _report(**override):
    return pedestal_report(**{**SAMPLE_INPUTS, **override}, title="t")


def test_committed_sample_matches_generator():
    assert SAMPLE.read_text(encoding="utf-8") == sample_report()


def test_sample_values_match_hand_calculation():
    text = sample_report()
    assert text.split("\n")[2] == "**PASS**: governing check bolt tension, utilisation 0.653 against 1.0."
    assert "| shell von Mises | 1 | 101.4 | 180.0 | MPa | 0.563 | PASS |" in text
    assert "| bolt tension | 2 | 522.7 | 800.0 | kN | 0.653 | PASS |" in text
    assert "| bolt shear | 2 | 58.7 | 400.0 | kN | 0.147 | PASS |" in text
    assert "| bolt interaction | 2 | 0.448 | 1.000 | - | 0.448 | PASS |" in text
    assert "| deck insert shear | 3 | 72.1 | 120.0 | MPa | 0.601 | PASS |" in text
    assert text.endswith("Screening result. Verify with a qualified engineer before use.\n")


def test_any_failing_check_fails_the_report():
    # 522727.3 N against 500 kN: tension UC 1.045 fails; interaction
    # 1.045455^2 + 0.146780^2 = 1.115 governs; shell and deck still pass
    text = _report(bolt_tension_capacity=5.0e5)
    assert text.split("\n")[2] == "**FAIL**: governing check bolt interaction, utilisation 1.115 against 1.0."
    assert "| bolt tension | 2 | 522.7 | 500.0 | kN | 1.045 | FAIL |" in text
    assert "| shell von Mises | 1 | 101.4 | 180.0 | MPa | 0.563 | PASS |" in text
    # deck shear 72.06 MPa against 70 MPa governs at 1.029
    assert _report(allowable_shear=7.0e7).split("\n")[2].startswith("**FAIL**: governing check deck")


def test_utilisation_just_over_one_never_reads_one():
    # allowable 1e-8 (relative) below the working shell stress: UC 1.00000001, FAIL
    text = _report(allowable_stress=101356549.14030823 / 1.00000001)
    assert "| shell von Mises | 1 | 101.4 | 101.4 | MPa | 1.00000001 | FAIL |" in text


def test_numpy_integer_inputs():
    text = _report(bolt_count=np.int32(24), axial_force=np.int64(-2_000_000),
                   allowable_stress=np.int32(180_000_000))
    assert text == _report()


@pytest.mark.parametrize("name", list(SAMPLE_INPUTS))
@pytest.mark.parametrize("bad", [
    float("nan"), None, True, np.bool_(False), "1.0", 1 + 0j,
    datetime.timedelta(1), datetime.datetime(2026, 1, 1), np.ma.masked,
])
def test_refuses_bad_inputs(name, bad):
    with pytest.raises((TypeError, ValueError)):
        _report(**{name: bad})


@pytest.mark.parametrize("bad", [None, 1, b"t"])
def test_refuses_non_text_title(bad):
    with pytest.raises(TypeError):
        pedestal_report(**SAMPLE_INPUTS, title=bad)
