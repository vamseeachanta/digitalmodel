"""Golden cases for the wave plus narrow-band VIV histogram (#7831).

Inputs and expected values are the synthetic cases of issue #7831; the
inner-wall cycles are the corrected values (ID/OD applied, inner-wall plane).
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.subsea.viv_analysis.measured_damage import narrow_band_damage_rate
from digitalmodel.subsea.viv_analysis.sn_parameters import SN_CURVES
from digitalmodel.subsea.viv_analysis.viv_histogram import (
    combine_wave_viv,
    rayleigh_bin_cycles,
    rayleigh_two_slope_damage,
)

D_SW_CP = (11.764, 3.0, 15.606, 5.0)
F1_AIR = (11.699, 3.0, 14.832, 5.0)
ID_OVER_OD = (273.0 - 2 * 20.0) / 273.0
WAVE_COUNTS = [3.0e6, 1.0e6, 3.0e5, 8.0e4, 2.0e4, 4.0e3]
OUTER_EDGES = [0, 10, 20, 30, 40, 50, 60]
INNER_EDGES = [0, 8, 16, 24, 32, 40, 48]

CASES = {
    1: (1.0, [(0.10, 1.0, 0.8), (0.05, 2.0, 1.0)], [(0.10, 4.0, 0.5), (0.05, 6.0, 0.6)]),
    2: (1.0, [(0.20, 5.0, 1.2), (0.10, 3.0, 1.5), (0.02, 8.0, 1.0)], [(0.20, 2.0, 0.6)]),
    3: (1.2, [(0.05, 1.0, 1.0)], [(0.30, 15.0, 0.4)]),
}
EXPECTED = {
    1: dict(d_out=(5.863593055e-4, 0.09928916131), d_in=(4.250239764e-4, 0.07128821634),
            plane="cross-flow",
            outer={0: 22648451.05, 1: 21705411.06, 2: 5244508.463, 5: 3143.549702, 6: 69.741722},
            outer_combined_0=82648451.05,
            inner={0: 20636442.55, 1: 22211676.81, 6: 315.4902637}),
    2: dict(d_out=(0.5025099469, 1.340249841e-3), d_in=(0.3466570411, 9.714833747e-4),
            plane="in-line",
            outer={0: 132815919.6, 1: 99152159.52, 2: 22770173.08, 5: 84975.49551, 6: 10271.13915},
            outer_combined_0=192815919.6,
            inner={0: 122489068.1, 1: 102922672.3, 6: 23385.58856}),
    3: dict(d_out=(7.01323375e-6, 10.99376557), d_in=(5.083559634e-6, 4.935187859),
            plane="cross-flow",
            outer={0: 5819046.961, 1: 14907746.56, 2: 18119080.53, 5: 5994402.267, 6: 2746937.081},
            outer_combined_0=65819046.96,
            inner={0: 5137214.917, 1: 13412576.29, 6: 3609948.815}),
}
# the golden values are printed to 10 significant figures
RTOL = 1e-8


def _run(case_no, wall):
    scf_v, inline, crossflow = CASES[case_no]
    outer = wall == "outer"
    return combine_wave_viv(
        OUTER_EDGES if outer else INNER_EDGES, WAVE_COUNTS, 1.0, 20.0, inline, crossflow,
        D_SW_CP if outer else F1_AIR, scf_viv_run=scf_v, wall=wall, id_over_od=ID_OVER_OD,
        scf=1.3 if outer else 1.0,
    )


@pytest.mark.parametrize("case_no", [1, 2, 3])
def test_golden_outer_wall(case_no):
    exp = EXPECTED[case_no]
    res = _run(case_no, "outer")
    assert res.damage_inline == pytest.approx(exp["d_out"][0], rel=RTOL)
    assert res.damage_crossflow == pytest.approx(exp["d_out"][1], rel=RTOL)
    assert res.plane == exp["plane"]
    assert len(res.edges) == 121 and res.edges[-1] == pytest.approx(1200.0)
    for i, value in exp["outer"].items():
        assert res.viv_counts[i] == pytest.approx(value, rel=RTOL), i
    assert res.combined_counts[0] == pytest.approx(exp["outer_combined_0"], rel=RTOL)
    assert res.wave_counts[0] == pytest.approx(6.0e7)
    assert res.wave_counts[6] == 0.0


@pytest.mark.parametrize("case_no", [1, 2, 3])
def test_golden_inner_wall_corrected(case_no):
    exp = EXPECTED[case_no]
    res = _run(case_no, "inner")
    assert res.damage_inline == pytest.approx(exp["d_in"][0], rel=RTOL)
    assert res.damage_crossflow == pytest.approx(exp["d_in"][1], rel=RTOL)
    assert res.plane == exp["plane"]
    for i, value in exp["inner"].items():
        assert res.viv_counts[i] == pytest.approx(value, rel=RTOL), i


def test_one_plane_is_used_not_the_sum():
    res = _run(1, "outer")
    _, _, crossflow = CASES[1]
    only = sum(rayleigh_bin_cycles(20 * 3.1536e7 * f * p, s, res.edges) for p, s, f in crossflow)
    np.testing.assert_allclose(res.viv_counts, only, rtol=1e-12)


def test_viv_cycles_sum_to_total_when_top_bin_is_in_the_tail():
    res = _run(1, "outer")
    _, _, crossflow = CASES[1]
    total = sum(20 * 3.1536e7 * f * p for p, _, f in crossflow)
    assert res.viv_counts.sum() == pytest.approx(total, rel=1e-9)


@pytest.mark.parametrize("sigma", [5.0, 20.0, 60.0])
def test_two_slope_damage_agrees_with_narrow_band_rate_in_air(sigma):
    c = SN_CURVES["DNV-D"]
    curve = (c.log_a1, c.m1, c.log_a2, c.m2)
    nu0, hours = 0.5, 10.0
    damage = rayleigh_two_slope_damage(nu0 * 3600 * hours, sigma, curve)
    assert damage == pytest.approx(narrow_band_damage_rate(sigma, nu0, "DNV-D") * hours, rel=5e-3)


def test_rayleigh_bin_cycles_closed_form():
    counts = rayleigh_bin_cycles(1000.0, 2.0, [0.0, 4.0, 8.0])
    q = lambda s: math.exp(-s * s / (8 * 4.0))  # noqa: E731
    assert counts == pytest.approx([1000 * (1 - q(4)), 1000 * (q(4) - q(8))], rel=1e-14)


def test_input_validation():
    with pytest.raises(ValueError, match="edges"):
        rayleigh_bin_cycles(1.0, 1.0, [0.0, 2.0, 1.0])
    with pytest.raises(ValueError, match="stress_rms"):
        rayleigh_bin_cycles(1.0, math.nan, [0.0, 1.0])
    with pytest.raises(ValueError, match="occurrence"):
        combine_wave_viv(OUTER_EDGES, WAVE_COUNTS, 1.0, 20.0, [(0.7, 1.0, 1.0), (0.5, 1.0, 1.0)],
                         [], D_SW_CP)
    with pytest.raises(ValueError, match="wall"):
        combine_wave_viv(OUTER_EDGES, WAVE_COUNTS, 1.0, 20.0, [], [], D_SW_CP, wall="middle")
    with pytest.raises(ValueError, match="wave_counts"):
        combine_wave_viv(OUTER_EDGES, WAVE_COUNTS[:-1], 1.0, 20.0, [], [], D_SW_CP)


@pytest.mark.parametrize("name", ["scf", "thickness_factor", "damage_factor"])
@pytest.mark.parametrize("value", [np.nan, np.inf, -1, 0])
def test_invalid_plane_factor(name, value):
    scf_v, inline, crossflow = CASES[3]
    with pytest.raises(ValueError, match=name):
        rayleigh_two_slope_damage(1, 5, D_SW_CP, **{name: value})
    with pytest.raises(ValueError, match=name):
        combine_wave_viv(OUTER_EDGES, WAVE_COUNTS, 1, 20, inline, crossflow,
                         D_SW_CP, scf_viv_run=scf_v, **{name: value})


@pytest.mark.parametrize("field", ["edges", "counts"])
def test_masked_wave_bin(field):
    edges = np.ma.array([0, 4, 8, 12], mask=field == "edges")
    counts = np.ma.array([100, 200, 300], mask=field == "counts")
    with pytest.raises(ValueError, match=field):
        combine_wave_viv(edges, counts, 1, 20, [], [], D_SW_CP, n_bins=3)
