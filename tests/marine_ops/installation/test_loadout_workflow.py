"""W4 step 4 workflow report (#6735). Expected values worked by hand.

Sample: 100 m box barge, lightship 20 t/m, ballast 3000 t in each 30 m group
(centres 15 m and 85 m), displacement 8000 t so buoyancy 80 t/m. Stage 2:
750 t cargo on [0, 10]; ballast aft 15000/7 t, fore 21750/7 t (step 1). Net
load 605/7 t/m on [0, 10], 80/7 on [10, 30], -60 on [30, 70]; shear 7650/7 t
at 30, zero at 30 + 127.5/7 m; M = 30250/7 + 137000/7 + 0.5 * 7650/7 * 127.5/7
= 33845.7 t m hogging. ABS (#4668 basis, 3-2-1/3.1): C1 = 10.75 - 2.04^1.5 =
7.8363, SMb = C1 * 0.01 * 96^2 * 30 * 1.65 = 35748 cm2 m, K = 0.629 +
33845.7 * 9.81 / (17.5 * SMb) = 1.160, SM = 4.146 m3, I = 0.03 * SM * 96 =
11.940 m4. Section: I = 2 * 0.72 * 3^2 + 2 * 0.012 * 6^3 / 12 = 13.392 m4,
SM = 13.392 / 3 = 4.464 m3, ratios 0.929 and 0.892.
"""

from pathlib import Path

import numpy as np
import pytest

from digitalmodel.marine_ops.installation import loadout_workflow as w

SAMPLE = Path(__file__).parents[3] / "docs/domains/marine_ops/w4-loadout-sample-report.md"


def _report(**kw):
    args = dict(w.SAMPLE_INPUTS, title="t")
    args.update(kw)
    return w.loadout_report(w.SAMPLE_BARGE, w.SAMPLE_SECTION, **args)


def test_sample_hand_values():
    text = w.sample_report()
    assert text.splitlines()[2].startswith("**PASS**")
    assert "| 2 | 10.0 | 750.0 | 5.00 | 2142.9 | 3107.1 | yes |" in text
    assert "Governing stage 2: still-water moment 33846 t m" in text
    assert "| deck section modulus | 3-2-1/3.1 | 4.1459 | 4.4640 | m3 | 0.929 | PASS |" in text
    assert "| moment of inertia | 3-2-1/5 | 11.9401 | 13.3920 | m4 | 0.892 | PASS |" in text
    assert text.rstrip().endswith(w.NOTICE)


def test_committed_sample_matches():
    assert SAMPLE.read_text(encoding="utf-8") == w.sample_report()


def test_over_capacity_fails():
    # Capacity 3050 t: stage 2 needs 3107.1 t fore, so FAIL while the girder runs.
    text = _report(capacity_t=[3050.0, 3050.0], initial_ballast_t=[3000.0, 3000.0])
    assert text.splitlines()[2].startswith("**FAIL**")
    assert "| 3107.1 | NO |" in text and "| PASS |" in text


def test_negative_ballast_not_established():
    # 7000 t of cargo exceeds the 6000 t of ballast it must replace.
    text = _report(cargo_mass_t=7000.0)
    assert "**FAIL**" in text and "Not established: a stage needs negative ballast" in text


def test_numpy_integer_inputs():
    text = _report(cargo_mass_t=np.int32(1500), front_m=np.array([5, 10, 20, 40, 60], np.int32))
    assert text == _report()


@pytest.mark.parametrize("key, value", [
    ("cargo_mass_t", float("nan")), ("cargo_mass_t", True), ("cargo_mass_t", None),
    ("cargo_length_m", np.bool_(True)), ("cargo_length_m", 1 + 2j),
    ("front_m", [5.0, float("nan")]), ("front_m", "5"), ("hull_length_m", float("inf")),
    ("lightship_t", True), ("tank_lcg_m", [15.0, None]), ("capacity_t", [4000.0]),
    ("initial_ballast_t", np.ma.masked_array([3000.0, 3000.0], [1, 0])),
])
def test_refuses_bad_inputs(key, value):
    with pytest.raises((TypeError, ValueError)):
        _report(**{key: value})


def test_refuses_bad_barge():
    with pytest.raises(TypeError):
        w.loadout_report(object(), w.SAMPLE_SECTION, title="t", **w.SAMPLE_INPUTS)
    bad = w.BargeDimensions(96.0, 30.0, True, 0.95)
    with pytest.raises(TypeError):
        w.loadout_report(bad, w.SAMPLE_SECTION, title="t", **w.SAMPLE_INPUTS)
