"""Box barge balanced on a cosine wave of the user's height (#9477).

Hand checks: a uniform box barge on a cosine wave one hull length long
carries no still-water moment, so its whole midship moment is the wave
moment  rho * B * H * L**2 / (4 * pi**2)  (crest amidships: hogging; trough
amidships: sagging) and its largest shear is  rho * B * H * L / (4 * pi)
at the quarter points. Both follow from integrating the wave buoyancy
rho * B * (H / 2) * cos(2 * pi * (x - L / 2) / L) once and twice.
"""

import math

import numpy as np
import pytest

from digitalmodel.naval_architecture.box_barge_wave_bending import (
    WeightStrip,
    box_barge_wave_bending,
)
from digitalmodel.naval_architecture.hull_girder_deflection import hull_girder_deflection
from digitalmodel.naval_architecture.hull_girder_screening import (
    AllowableCurve,
    LoadStrip,
    _at,
    still_water_from_strips,
    utilization_at_frames,
)

RHO = 1.025  # t/m3, caller's choice for these checks
B, D, L, H = 20.0, 8.0, 100.0, 5.0


def _uniform(weight_t_per_m=82.0):  # draft 82 / (1.025 * 20) = 4.0 m
    return [WeightStrip(L, weight_t_per_m)]


def _three_strip():
    # Displacement 8200 t (draft 4.0 m), sagging distribution, symmetric.
    return [WeightStrip(25.0, 60.0), WeightStrip(75.0, 104.0), WeightStrip(100.0, 60.0)]


def _run(strips, case, **kw):
    return box_barge_wave_bending(
        strips, breadth_m=B, depth_m=D, water_density_t_m3=RHO,
        wave_height_m=H, wave_length_m=L, case=case, **kw,
    )


def _mid(result):
    x = np.asarray(result.x_m)
    return float(np.interp(L / 2, x, result.bending_moment_t_m))


def test_uniform_barge_hogging_matches_closed_form():
    out = _run(_uniform(), "hogging")
    expected = RHO * B * H * L**2 / (4 * math.pi**2)  # 25 963.5 t m
    assert _mid(out) == pytest.approx(expected, rel=1e-4)
    assert out.max_hogging_t_m == pytest.approx(expected, rel=1e-4)
    assert abs(out.max_shear_t) == pytest.approx(RHO * B * H * L / (4 * math.pi), rel=1e-4)
    assert out.closure_ok


def test_uniform_barge_sagging_is_the_mirror():
    out = _run(_uniform(), "sagging")
    expected = -RHO * B * H * L**2 / (4 * math.pi**2)
    assert _mid(out) == pytest.approx(expected, rel=1e-4)
    assert out.max_hogging_t_m == pytest.approx(0.0, abs=1e-6 * abs(expected))


def test_still_case_equals_the_still_water_strip_integration():
    still = _run(_three_strip(), "still")
    draft_buoyancy = RHO * B * 4.0
    ref = still_water_from_strips(
        [LoadStrip(25.0, 60.0, draft_buoyancy), LoadStrip(75.0, 104.0, draft_buoyancy),
         LoadStrip(100.0, 60.0, draft_buoyancy)]
    )
    # Hand check: M(25) = -11 * 25**2 = -6875; M(50) = -6875 - 550 * 25 + 11 * 25**2.
    assert ref.max_sagging_t_m == pytest.approx(-13_750.0, rel=1e-12)
    assert _mid(still) == pytest.approx(ref.max_sagging_t_m, rel=1e-9)
    assert still.equilibrium["mean_draft_m"] == pytest.approx(4.0, rel=1e-9)
    assert still.equilibrium["trim_slope"] == pytest.approx(0.0, abs=1e-12)


@pytest.mark.parametrize("case, sign", [("hogging", 1.0), ("sagging", -1.0)])
def test_wave_moment_superposes_on_still_water(case, sign):
    """A wall-sided box stays linear: wave case = still water + wave moment."""
    still = _mid(_run(_three_strip(), "still"))
    wave = _mid(_run(_three_strip(), case))
    assert wave - still == pytest.approx(sign * RHO * B * H * L**2 / (4 * math.pi**2), rel=1e-4)


def test_trough_that_uncovers_the_bottom_is_refused():
    with pytest.raises(ValueError, match="bottom"):
        box_barge_wave_bending(
            _uniform(), breadth_m=B, depth_m=D, water_density_t_m3=RHO,
            wave_height_m=9.0, wave_length_m=L, case="hogging",
        )


def test_crest_over_the_deck_is_refused():
    with pytest.raises(ValueError, match="deck"):
        box_barge_wave_bending(
            _uniform(), breadth_m=B, depth_m=5.0, water_density_t_m3=RHO,
            wave_height_m=4.0, wave_length_m=L, case="hogging",
        )


@pytest.mark.parametrize("bad", [
    dict(case="storm"), dict(wave_height_m=-1.0), dict(wave_length_m=0.0),
    dict(breadth_m=float("nan")), dict(water_density_t_m3=0.0),
])
def test_bad_inputs_are_refused(bad):
    args = dict(breadth_m=B, depth_m=D, water_density_t_m3=RHO,
                wave_height_m=H, wave_length_m=L, case="hogging")
    args.update(bad)
    with pytest.raises(ValueError):
        box_barge_wave_bending(_uniform(), **args)


def test_result_feeds_midship_deflection():
    out = _run(_uniform(), "hogging")
    e_pa, i_m4 = 2.0e11, 10.0
    defl = hull_girder_deflection(out, youngs_modulus_pa=e_pa, second_moment_m4=i_m4)
    # Hogging lifts midship above the ends.
    assert defl.midship_deflection_m > 0
    # Free ends give M = (M0 / 2) * (1 + cos(2 pi s / L)) (s from midship).
    # EI w'' = -M: the constant half lifts midship by (M0 / 2) L^2 / 8 EI,
    # the cosine half by (M0 / 2) * 2 (L / 2 pi)^2 / EI, over the chord.
    m0 = RHO * B * H * L**2 / (4 * math.pi**2) * 9.81e3
    expected = m0 * (L**2 / 16 + (L / (2 * math.pi)) ** 2) / (e_pa * i_m4)
    assert defl.midship_deflection_m == pytest.approx(expected, rel=1e-3)


def test_trough_between_stations_is_refused():
    """Review of #9495: a 50 m wave on two stations per strip samples only crests.

    Mean draft 4.0 m minus the 4.5 m half height leaves -0.5 m at the troughs
    (x = 25 m and 75 m), which the stations never see.
    """
    with pytest.raises(ValueError):
        box_barge_wave_bending(
            _uniform(), breadth_m=B, depth_m=D, water_density_t_m3=RHO,
            wave_height_m=9.0, wave_length_m=50.0, case="hogging", stations_per_strip=2,
        )


def test_continuous_waterline_minimum_is_checked_between_stations():
    """The analytic trough is found even when the grid resolves the wave."""
    # 5 m wave, 50 m long: troughs at x = 25 and 75 m give 4.0 - 2.5 = 1.5 m.
    out = box_barge_wave_bending(
        _uniform(), breadth_m=B, depth_m=D, water_density_t_m3=RHO,
        wave_height_m=5.0, wave_length_m=50.0, case="hogging", stations_per_strip=401,
    )
    assert out.equilibrium["min_draft_m"] == pytest.approx(1.5, abs=1e-6)
    assert out.equilibrium["max_draft_m"] == pytest.approx(6.5, abs=1e-6)


def test_unequal_strips_close_with_the_sampled_wave_quadrature():
    # Two intervals per strip, 20 m aft and 30 m forward. The mean is
    # (40*80 + 60*84)/100 = 82.4 t/m. Excess forward moment is
    # 40*2.4*30 + 60*1.6*20 = 4800 t m. The linear buoyancy's moment about
    # midlength is rho*B*theta*100**3/12, exact for any grid (review r7.1).
    result = _run([WeightStrip(40, 80), WeightStrip(100, 84)], "still",
                  stations_per_strip=np.int32(2))
    assert result.equilibrium["trim_slope"] == pytest.approx(4800 / (100**3 / 12 * RHO * B))
    assert result.closure_ok
    assert result.bending_moment_t_m[-1] == pytest.approx(0, abs=1e-9)


@pytest.mark.parametrize("field", [
    "breadth_m", "depth_m", "water_density_t_m3", "wave_height_m", "wave_length_m",
    "stations_per_strip", "x_end_m", "weight_t_per_m",
])
def test_wave_measurements_are_real_before_sampling(field):
    args = dict(breadth_m=B, depth_m=D, water_density_t_m3=RHO,
                wave_height_m=H, wave_length_m=L, case="still")
    for bad in (True, np.bool_(True), None, np.nan, np.ma.masked, 1j, "bad",
                np.timedelta64(20, "s"), np.datetime64("2020-01-01")):
        strip = dict(x_end_m=L, weight_t_per_m=82)
        if field in strip:
            strip[field] = bad
        else:
            args[field] = bad
        with pytest.raises((TypeError, ValueError), match=field):
            box_barge_wave_bending([WeightStrip(**strip)], **args)


def _limit(value):
    return AllowableCurve((0.0, L), (value, value), (value, value))


def test_mirrored_frames_between_stations_agree_review_r7():
    """Review r7.1: station moments and frame evaluation use one integral.

    Uniform barge on a hull-length crest: M(x) = 51.25 (100 / 2 pi)^2
    (1 - cos(2 pi x / 100)), so M(11) = M(89) = 2979.146 t m. On a 5 m grid
    the old trapezoidal station moments gave 2934.459 aft and 2910.837
    forward, so a 2920 t m allowable failed aft and passed forward.
    """
    out = _run(_uniform(), "hogging", stations_per_strip=20)
    aft, fwd = utilization_at_frames(
        out, [("aft", 11.0), ("forward", 89.0)], _limit(5000.0), _limit(2920.0)
    )
    assert fwd.bending_moment_t_m == pytest.approx(aft.bending_moment_t_m, rel=1e-12)
    assert (aft.status, fwd.status) == ("fail", "fail")
    exact = 51.25 * (L / (2 * math.pi)) ** 2 * (1 - math.cos(2 * math.pi * 11 / L))
    assert exact == pytest.approx(2979.146, abs=1e-3)
    # Linear interpolation of the cosine load on 5 m stations; 1 % on this grid.
    assert aft.bending_moment_t_m == pytest.approx(exact, rel=1e-2)
    fine = _run(_uniform(), "hogging")
    rows = utilization_at_frames(fine, [("aft", 11.0), ("forward", 89.0)])
    assert [r.bending_moment_t_m for r in rows] == pytest.approx([exact, exact], rel=1e-4)


def test_moment_is_continuous_at_every_station_review_r7():
    out = _run(_three_strip(), "sagging", stations_per_strip=20)
    for xi, mi in zip(out.x_m[1:], out.bending_moment_t_m[1:]):
        _, before = _at(out, xi - 1e-9)
        assert before == pytest.approx(mi, abs=1e-5)
