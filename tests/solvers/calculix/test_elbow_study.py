"""Three-mesh convergence study of the elbow peak moment (#6444).

Hand values only: a synthetic elbow (R = 300, r = 100, t = 5, L = 300, mm
and MPa) with a two-point bilinear curve, no paper data.
"""

import math
import shutil
from pathlib import Path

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


# Three ccx solves take over a minute where ccx is installed, so this runs
# in the nightly run (slow), not in the pull request gate.
@needs_ccx
@pytest.mark.slow
@pytest.mark.timeout(1800)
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


# Follow-up to #6936 (after-merge read): element_size refuses every mesh that
# elbow_mesh refuses (CHANGES 1).
@pytest.mark.parametrize("args", [
    (300, 100, 0, (8, 2, 2)),      # L = 0 with tangent rows (was 78.540)
    (300, 100, 300, (8, 4, 0)),    # L > 0 with no tangent rows (was 145.030)
    (300, 100, 300, (8, 3, 2)),    # odd along_bend (was 109.632)
    (300, 100, 300, (9, 4, 2)),    # odd circumferential (was 96.687)
    (100, 100, 300, (8, 4, 2)),    # r = R (was 86.213)
    (100, 300, 300, (8, 4, 2)),    # r > R (was 149.325)
    (300, 100, 300, (np.int64(9), np.int32(4), np.int16(2))),
    (300, 100, 0.0, (8, 2, np.int8(2))),
    (300, 100, float("nan"), (8, 4, 0)),
])
def test_element_size_refuses_what_elbow_mesh_refuses(args):
    with pytest.raises(ValueError):
        element_size(*args)


def test_element_size_accepts_numpy_integers_and_zero_tangent():
    # A = 2 pi 100 (pi 300/2 + 0) = 296088.132 mm2; n = 8 (2 + 0) = 16;
    # h = sqrt(296088.132 / 16) = 136.035 mm.
    assert element_size(300, 100, 0, (np.int64(8), np.int32(2), np.int8(0))) == (
        pytest.approx(136.035, abs=1e-3))


def _fake_ccx(monkeypatch, tmp_path, scale):
    """Patch ccx: M = scale * f(h) sin(pi phi / 0.4) on phi = 0.02 ... 0.30.

    f(h) = 1e8 (1 + (h / 1000)**2), so p = 2 and the extrapolated peak is 1e8.
    The peak sits at phi = 0.2 (index 9), where sin(pi / 2) = 1.
    """
    from digitalmodel.solvers.calculix import elbow_study as study

    calls = []

    def run(cmd, cwd, **kw):
        calls.append(sorted(p.name for p in tmp_path.iterdir()))
        return type("Out", (), {"stdout": "", "returncode": 0})()

    def curve(dat, mesh):
        level = tuple(int(n) for n in Path(dat).stem.split("_")[1:])
        h = element_size(300.0, 100.0, 300.0, level)
        phi = 0.02 * np.arange(1, 16)
        f = 1e8 * (1 + (h / 1000) ** 2)
        return scale * phi, scale * f * np.sin(np.pi * phi / 0.4)

    monkeypatch.setattr(study.shutil, "which", lambda name: "/fake/ccx")
    monkeypatch.setattr(study.subprocess, "run", run)
    monkeypatch.setattr(study, "moment_rotation", curve)
    return calls


@pytest.mark.parametrize("end_rotation", [0.3, -0.3, np.float64(-0.3)])
def test_study_gives_the_peak_for_closing_and_opening(monkeypatch, tmp_path,
                                                      end_rotation):
    # CHANGES 2: an opening run (end_rotation < 0) gives negative rotation and
    # moment; the study reads them by the sign of end_rotation.
    calls = _fake_ccx(monkeypatch, tmp_path, math.copysign(1.0, end_rotation))
    study = _study(tmp_path, end_rotation=end_rotation)
    # h = 59.208 / 83.733 / 145.030 mm; f = 1e8 (1 + h**2 / 1e6):
    # 100350562.1, 100701124.2, 102103372.7 (h**2 = 3505.621, 7011.242,
    # 21033.727 mm2, since A / n with A = 673079.25 and n = 192, 96, 32).
    assert [lv.peak.moment for lv in study.levels] == pytest.approx(
        [100350562.1, 100701124.2, 102103372.7], abs=0.1)
    assert all(lv.peak.index == 9 and lv.peak.passed for lv in study.levels)
    assert study.gci.p == pytest.approx(2.0, rel=1e-9)
    assert study.gci.f_ext == pytest.approx(1e8, rel=1e-9)
    # NOTE 1: all three decks exist before the first ccx run.
    assert calls[0] == ["elbow_12_4_2.inp", "elbow_16_6_3.inp", "elbow_8_2_1.inp"]


def test_study_refuses_close_sizes_before_running(monkeypatch, tmp_path):
    # NOTE 1: (16,8,4)/(18,8,4)/(20,8,4): h ratios sqrt(18/16) = 1.061 and
    # sqrt(20/18) = 1.054, both below 1.1; refused before any deck or run.
    calls = _fake_ccx(monkeypatch, tmp_path, 1.0)
    with pytest.raises(ValueError, match="at least 1.1"):
        _study(tmp_path, levels=[(16, 8, 4), (18, 8, 4), (20, 8, 4)])
    assert calls == [] and not list(tmp_path.iterdir())
