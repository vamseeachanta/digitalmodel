"""Independent checks on Morison integration, wave bases and response."""
import json
import sys

import numpy as np
import pytest

from digitalmodel.current_loads.profiles import TabulatedProfile
from digitalmodel.wave_loads import codes, dynamic, dynamic_report
from digitalmodel.wave_loads.loads import morison_member_load
from digitalmodel.wave_loads.theory import AiryWave


def test_unsigned_step():
    y = dynamic.response(np.array([100, 100], dtype=np.uint16), .1, 10, 0)
    assert y[1] == pytest.approx(.1*.1**2 / (2*(1+(np.pi*.1/10)**2)))


@pytest.mark.parametrize("period", [6, 10])
def test_override_cannot_bypass_breaking(period, monkeypatch):
    # Force a breaking apparent period even when the absolute period is viable.
    monkeypatch.setattr(codes, "apparent_period", lambda *args: (6, 0, 0))
    with pytest.raises(ValueError, match="break"):
        codes.evaluate(codes.reference_bases()[6], 10, period, 100, 1, 0)


def test_unknown_coefficient_rule():
    with pytest.raises(ValueError, match="coefficient_rule"):
        codes.WaveBasis(codes.DNV, "rough", "DNV", 1, "power_1_7").coefficients(6.6272)


def test_profile_kinks():
    profile = TabulatedProfile((0, 40, 45, 1000), (1, 1, 0, 0), 1000)
    wave = AiryWave(1, 10, 1000, "none")
    # Integral of U^2 + 2 U u + u^2 at crest, u = pi/10 exp(-ks).
    expected = 512.5 * (40 + 5/3 + 12.78267 + 1.22583)
    assert morison_member_load(wave, 1, 1, 0, current=profile).base_shear == pytest.approx(expected, rel=1e-5)


@pytest.mark.parametrize("period, start, end, speed, shear, moment", [
    (7, 900, 950, .40, 90296.371276, 53984860.024257),
    (5, 600, 625, .45, 77087.747758, 56858343.751931),
])
def test_deep_water_surface_load_at_minimum_resolution(period, start, end, speed, shear, moment):
    # Independent reference: integrate U², 2Uu, u² and omega*u by adaptive
    # quadrature, with and without the lever (1000 - s). The Airy velocity
    # amplitude is omega*cosh(k*(1000-s))/sinh(1000*k) for a 1 m amplitude.
    # Solve d/dtheta of A+B*cos+C*cos²+D*sin = 0
    # in the first quadrant separately for force and moment.
    wave = AiryWave(2, period, 1000, "none")
    profile = TabulatedProfile((0, start, end, 1000), (speed, speed, 0, 0), 1000)
    load = morison_member_load(wave, 1, 1.05, 1.2, current=profile,
                               n_z=np.int32(8), n_phase=np.int32(8))
    assert load.base_shear == pytest.approx(shear, rel=1e-8)
    assert load.overturning_moment == pytest.approx(moment, rel=1e-8)


@pytest.mark.parametrize("name", ["wave", "current"])
@pytest.mark.parametrize("bad", [True, np.bool_(True), np.ma.masked, np.nan, np.timedelta64(8, "s"),
                                 np.datetime64("NaT"), 1j, "invalid"])
def test_member_requires_wave_and_profile_objects(name, bad):
    args = dict(wave=AiryWave(2, 7, 1000), diameter=1, cd=1, cm=1)
    args[name] = bad
    with pytest.raises(ValueError, match=name):
        morison_member_load(**args)


def test_detuned_water_peak():
    cfg = dict(dynamic.DEFAULT, periods_s=[16.16], damping_ratios=[.01], mass_kg=1e7)
    row = next(r for r in dynamic.study(cfg) if r["case"] == "wave_current")
    # Periodic steady state by transfer function, independent of Newmark.
    force = dynamic.water_force(np.arange(4096)*16/4096)
    r = np.arange(2049)*16.16/16
    spring_force = np.fft.irfft(np.fft.rfft(force)/(1-r*r+.02j*r))
    peak = np.abs(spring_force).max() / (1e7*(2*np.pi/16.16)**2)
    assert peak == pytest.approx(.630006, abs=1e-6)
    assert row["peak_response_m"] == pytest.approx(peak, rel=.005)


def test_coefficient_step_holds_profile_fixed():
    # Both rough rows use Cd 1.05 and Cm 1.2 at reference KC.
    assert codes.spread_by_step(codes.reference_spread())["coefficient_rule"] == pytest.approx(
        {"shear": 1, "moment": 1})


@pytest.mark.parametrize("name", ["n_z", "n_phase"])
@pytest.mark.parametrize("count", [True, 1, 8.5])
def test_integration_resolution(name, count):
    with pytest.raises(ValueError, match=name):
        morison_member_load(AiryWave(2, 16, 100, "none"), 1, 1, 0, **{name: count})


def test_fractional_damping(tmp_path, monkeypatch):
    config = tmp_path / "input.json"
    config.write_text(json.dumps(dict(dynamic.DEFAULT, periods_s=[20], damping_ratios=[.005])))
    monkeypatch.setattr(sys, "argv", ["report", "--input", str(config), "--output", str(tmp_path)])
    dynamic_report.main()
    assert "| wave_current | 20 | 0.5% |" in (tmp_path / "dynamic-tables.md").read_text()


def _spectral_peak(force_of_time, period, damping, per_second=96):
    """Periodic steady-state peak by transfer function; no time integrator."""
    t = np.arange(3600*per_second)/per_second
    force = force_of_time(t)
    r = np.fft.rfftfreq(len(force), 1/per_second)*period
    x = np.fft.irfft(np.fft.rfft(force)/(1-r*r+2j*damping*r), n=len(force))
    return np.abs(x).max()/(1000*(2*np.pi/period)**2)


def test_wind_and_combined_peaks_converge_independently():
    # The water peak alone converges at 1/12 s, where this wind peak is 1.99% low.
    from digitalmodel.wind.mooring import comparison, spectrum_series
    source = .5*1.225*spectrum_series(comparison()[0]["U_m_s"], 8)**2
    wind = lambda t: np.interp(t, np.arange(len(source)+1)*.5, np.r_[source, source[0]])
    rows = dynamic.study(dict(dynamic.DEFAULT, periods_s=[7.7], damping_ratios=[.005]))
    got = {r["case"]: r["peak_response_m"] for r in rows if r["seed"] == 8}
    expected_wind = _spectral_peak(wind, 7.7, .005)
    assert expected_wind == pytest.approx(2.847412, abs=2e-5)
    assert got["wind"] == pytest.approx(expected_wind, rel=.005)
    combined = _spectral_peak(lambda t: wind(t)+dynamic.water_force(t), 7.7, .005)
    assert got["combined"] == pytest.approx(combined, rel=.005)


def test_refinement_waits_for_every_peak(monkeypatch):
    # Water converges at once; one wind seed keeps moving until the fourth step.
    wind_peaks = iter([1., 1.1, 1.2, 1.201, 1.2011])
    monkeypatch.setattr(dynamic, "_solve", lambda cfg, p, z, dt, winds: dt)
    monkeypatch.setattr(dynamic, "_peaks", lambda dt: np.array([5., next(wind_peaks)]))
    dt, solution = dynamic.converged_solution(None, 10, .01, {}, .25)
    assert dt == solution == .25/8


def test_refinement_refuses_unconverged_wind(monkeypatch):
    wind_peaks = iter(np.arange(1, 10.))
    monkeypatch.setattr(dynamic, "_solve", lambda cfg, p, z, dt, winds: dt)
    monkeypatch.setattr(dynamic, "_peaks", lambda dt: np.array([5., next(wind_peaks)]))
    with pytest.raises(ValueError, match="converge"):
        dynamic.converged_solution(None, 10, .01, {}, .25)


@pytest.mark.parametrize("key,value", [
    ("mass_kg", True), ("mass_kg", np.bool_(True)), ("mass_kg", float("nan")),
    ("mass_kg", None), ("mass_kg", 1000+0j), ("mass_kg", "1000"),
    ("mass_kg", np.timedelta64(1000, "s")), ("max_dt_s", np.datetime64("2026-01-01")),
    ("periods_s", [True, 2.]), ("periods_s", [np.nan]), ("periods_s", [1+0j]),
    ("periods_s", np.ma.masked_array([1., 2.], mask=[0, 1])), ("periods_s", ["5"]),
    ("periods_s", np.array([10], dtype="timedelta64[s]")), ("periods_s", [None]),
    ("damping_ratios", [np.bool_(True)]), ("seeds", list(range(9))+[True]),
    ("seeds", list(range(9))+[np.timedelta64(9, "s")]), ("seeds", list(range(9))+[9.]),
    ("seeds", list(range(9))+[np.nan]), ("seeds", list(range(9))+[-1]),
])
def test_config_domain(key, value):
    with pytest.raises(ValueError):
        dynamic.validate(dict(dynamic.DEFAULT, **{key: value}))


def test_config_accepts_numpy_integers():
    dynamic.validate(dict(dynamic.DEFAULT, seeds=list(np.arange(10, dtype=np.int32)),
                          mass_kg=np.int32(1000), periods_s=np.array([16], dtype=np.int32)))
