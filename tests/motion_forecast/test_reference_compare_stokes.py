"""Error vs lead against a closed-form nonlinear reference (#1357).

The reference is the deep-water third-order Stokes regular wave, the limit a
HOS-class solver converges to for a regular sea:

    eta = a {[1 + (ka)^2/8] cos th + (ka/2) cos 2th + (3/8)(ka)^2 cos 3th}
    omega = sqrt(g k) (1 + (ka)^2 / 2),    th = k x - omega t

The linear forecast keeps the first-harmonic amplitude a1 = a [1 + (ka)^2/8]
and the linear frequency omega0 = sqrt(g k). Worked by hand, the binned
normalized error is

    nrmse^2 = 4 <sin^2(d_omega t / 2)>_bin + (h2^2 + h3^2) / a1^2

with d_omega = omega - omega0, h2 = a (ka)/2, h3 = (3/8) a (ka)^2: a phase
drift that grows with lead on top of a constant bound-harmonic floor. The
table in ``motion_forecast/docs/reference-compare.md`` comes from this test.
"""

import re
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.motion_forecast.models import GRAVITY, WaveComponent, WaveForecast
from digitalmodel.motion_forecast.reference_compare import error_vs_lead

OMEGA0 = 2.0 * np.pi / 10.0                 # 10 s linear period
K = OMEGA0**2 / GRAVITY                     # deep-water wavenumber
T = np.arange(0.0, 300.0, 0.05)
EDGES = np.arange(0.0, 301.0, 30.0)         # 3 whole linear periods per bin
KAS = (0.05, 0.1, 0.2)
DOC = (Path(__file__).resolve().parents[2] / "src" / "digitalmodel"
       / "motion_forecast" / "docs" / "reference-compare.md")


def _stokes_case(ka):
    a = ka / K
    a1 = a * (1.0 + ka**2 / 8.0)
    h2, h3 = a * ka / 2.0, 3.0 / 8.0 * a * ka**2
    omega = OMEGA0 * (1.0 + ka**2 / 2.0)
    th = -omega * T                          # at x = 0
    ref = a1 * np.cos(th) + h2 * np.cos(2 * th) + h3 * np.cos(3 * th)
    fc = WaveForecast(components=[WaveComponent(OMEGA0, a1, 0.0)], horizon=60.0)
    return fc, ref, a1, h2, h3, omega - OMEGA0


def _hand_nrmse(a1, h2, h3, d_omega):
    al = d_omega / 2.0
    t1, t2 = EDGES[:-1], EDGES[1:]
    mean_sin2 = 0.5 - (np.sin(2 * al * t2) - np.sin(2 * al * t1)) / (
        4.0 * al * (t2 - t1))
    return np.sqrt(4.0 * mean_sin2 + (h2**2 + h3**2) / a1**2)


@pytest.mark.parametrize("ka", KAS)
def test_stokes_reference_error_matches_hand_formula(ka):
    fc, ref, a1, h2, h3, d_omega = _stokes_case(ka)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    hand = _hand_nrmse(a1, h2, h3, d_omega)
    # The hand formula is the slowly varying part of the squared error only;
    # the terms at about twice the wave frequency and above, and the cross
    # terms between harmonics, do not average out exactly over a bin. This is
    # one combined bound, |diff| <= 0.01 + 0.01 |hand|; the separate measured
    # gaps quoted in the docs are checked in the docs-sentence test below.
    np.testing.assert_allclose(res["nrmse"], hand, rtol=0.01, atol=0.01)
    rising = np.diff(hand) > 0                      # until drift reaches pi
    assert np.all(np.diff(res["nrmse"])[rising] > 0)
    assert list(res["inside_horizon"]) == [True, True] + [False] * 8


def test_stokes_first_bin_hand_value():
    # ka = 0.1: floor^2 = (0.05^2 + 0.00375^2) / 1.00125^2 = 0.002508;
    # drift d_omega = 0.005 * 0.6283 = 0.003142 rad/s, so over 0-30 s
    # 4 <sin^2(d_omega t/2)> ~ <(d_omega t)^2> = (0.003142 * 30)^2 / 3 = 0.002961;
    # nrmse = sqrt(0.002508 + 0.002961) = 0.0740 by hand. The computed value
    # is 0.0715: the 0.0025 gap is the cross term between the harmonics,
    # which does not average out over one bin, and abs = 0.004 covers it.
    fc, ref, *_ = _stokes_case(0.1)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    assert res["nrmse"][0] == pytest.approx(0.0740, abs=0.004)


def _computed_and_hand(ka):
    fc, ref, a1, h2, h3, d_omega = _stokes_case(ka)
    res = error_vs_lead(fc, ref, 0.0, 0.0, T, lead_edges=EDGES)
    return res["nrmse"], _hand_nrmse(a1, h2, h3, d_omega)


def test_doc_tolerance_sentence_matches_measured_gaps():
    # The docs page states two bounds that must both hold: a largest absolute
    # gap and a largest relative gap between the computed and hand values.
    text = " ".join(DOC.read_text(encoding="utf-8").split())
    m = re.search(r"agree with that formula within ([0-9.]+) absolute"
                  r"[^.]*?([0-9.]+) % relative", text)
    assert m, "tolerance sentence not found in the docs page"
    stated_abs, stated_rel = float(m.group(1)), float(m.group(2)) / 100.0
    gaps = [_computed_and_hand(ka) for ka in KAS]
    max_abs = max(np.max(np.abs(r - h)) for r, h in gaps)
    max_rel = max(np.max(np.abs(r - h) / h) for r, h in gaps)
    assert max_abs <= stated_abs, (max_abs, stated_abs)
    assert max_rel <= stated_rel, (max_rel, stated_rel)
    # The stated bounds are the measured gaps rounded up, not loose limits.
    assert stated_abs - max_abs < 0.001, (max_abs, stated_abs)
    assert stated_rel - max_rel < 0.001, (max_rel, stated_rel)
    # "Both gaps are largest in the first two bins."
    for r, h in gaps:
        assert np.argmax(np.abs(r - h)) in (0, 1)
        assert np.argmax(np.abs(r - h) / h) in (0, 1)


def test_doc_table_matches_computed_values():
    # The Stokes table is the first table of the "## Result" section.
    section = DOC.read_text(encoding="utf-8").split("## Result", 1)[1]
    section = section.split("\n## ", 1)[0]
    rows = [ln for ln in section.splitlines()
            if re.match(r"\| \d+–\d+ \|", ln)]
    table = np.array([[float(c) for c in ln.strip("|").split("|")[1:]]
                      for ln in rows])
    assert table.shape == (len(EDGES) - 1, len(KAS))
    computed = np.column_stack([_computed_and_hand(ka)[0] for ka in KAS])
    np.testing.assert_allclose(table, computed, rtol=0, atol=0.0005)
