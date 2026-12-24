"""Three-mesh convergence study of the elbow peak moment (#6444).

Hand values only: a synthetic elbow (R = 300, r = 100, t = 5, L = 300, mm
and MPa) with a two-point bilinear curve, no paper data.
"""

import math
import shutil

import numpy as np
import pytest

from digitalmodel.solvers.calculix.elbow_study import element_size, peak_moment_study

DECK = dict(thickness=5.0, youngs_modulus=200000.0, poisson_ratio=0.3,
            end_rotation=0.3, increments=15,
            plastic_rows=[(240.0, 0.0), (300.0, 0.05)])
LEVELS = [(8, 2, 1), (12, 4, 2), (16, 6, 3)]


def test_element_size_by_hand():
    # A = 2 pi 100 (pi 300 / 2 + 600) = 628.319 * 1071.239 = 673079.25 mm2;
    # n = 8 (4 + 2 * 2) = 64; h = sqrt(673079.25 / 64) = 102.552 mm.
    assert element_size(300, 100, 300, (8, 4, 2)) == pytest.approx(102.552, abs=1e-3)
    assert element_size(300, 100, 300, (8, 4, 2)) == pytest.approx(
        2 * element_size(300, 100, 300, (16, 8, 4)), rel=1e-12)
    assert element_size(np.int32(300), 100.0, 0, (np.int64(8), 2, 0)) == (
        pytest.approx(math.sqrt(2 * math.pi * 100 * math.pi * 150 / 16)))


BAD = [float("nan"), math.inf, None, True, np.bool_(True), 1 + 0j, "5",
       np.timedelta64(1, "s"), np.datetime64("2026-01-01")]


@pytest.mark.parametrize("value", BAD, ids=repr)
@pytest.mark.parametrize("slot", range(6))
def test_element_size_refuses_bad_values(slot, value):
    args = [300.0, 100.0, 300.0, 8, 4, 2]
    args[slot] = value
    with pytest.raises((TypeError, ValueError)):
        element_size(*args[:3], tuple(args[3:]))


def _study(tmp_path, **change):
    kw = dict(tangent_length=300.0, levels=LEVELS, workdir=tmp_path, **DECK)
    kw.update(change)
    return peak_moment_study(300.0, 100.0, **kw)


@pytest.mark.parametrize("change", [
    {"levels": LEVELS[:2]}, {"levels": LEVELS + [(20, 4, 2)]}, {"levels": "abc"},
    {"levels": [(8, 2, 1), (8, 2, 1), (16, 4, 2)]},
    {"levels": [(8, 2), (12, 3, 2), (16, 4, 2)]},
    {"levels": [(8, 2, 1.0), (12, 3, 2), (16, 4, 2)]},
    {"levels": [(8, True, 1), (12, 3, 2), (16, 4, 2)]},
    {"tangent_length": float("nan")}, {"tangent_length": None},
    {"thickness": float("nan")}, {"pressure": -1.0}, {"end_rotation": True},
])
def test_study_refuses_bad_input_before_running(tmp_path, change):
    with pytest.raises((TypeError, ValueError)):
        _study(tmp_path, **change)
    assert not list(tmp_path.iterdir())  # nothing written, ccx not started


needs_ccx = pytest.mark.skipif(shutil.which("ccx") is None, reason="ccx not on PATH")


@needs_ccx
def test_study_runs_three_meshes_past_the_peak(tmp_path):
    study = _study(tmp_path)
    sizes = [level.element_size for level in study.levels]
    assert sizes == sorted(sizes) and [lv.divisions for lv in study.levels] == [
        (16, 6, 3), (12, 4, 2), (8, 2, 1)]
    assert all(level.peak.passed for level in study.levels)
    assert study.gci.f == tuple(level.peak.moment for level in study.levels)
    assert study.gci.h == tuple(sizes)


@needs_ccx
def test_study_refuses_a_run_that_stops_before_the_peak(tmp_path):
    with pytest.raises(ValueError, match="before its peak"):
        _study(tmp_path, end_rotation=0.01, increments=3)
