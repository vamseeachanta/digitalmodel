"""VIV digital twin worked example (#5831, step 4): examples/subsea/viv_digital_twin_worked_example.py.

Hand case (no noise): pinned tube, D = 0.5 m, L = 50 m, E = 207 000 MPa, r = D/2.
Crown stress range of mode 1 at amplitude A: S = 2 E r A (pi/L)^2.
A/D = 0.3 -> S = 61.290 MPa; A/D = 0.4 -> S = 81.720 MPa. Curve D in air,
m = 3 branch (N < 1e7 for both): N = 10^(12.164 - 3 log10 S).
Damage per hour = f_n * 3600 / N, so measured / predicted = (0.3/0.4)^3 = 27/64.
"""

import importlib.util
import math
import re
import sys
from pathlib import Path

import numpy as np
import pytest

ROOT = Path(__file__).resolve().parents[3]
SCRIPT = ROOT / "examples" / "subsea" / "viv_digital_twin_worked_example.py"
DOC = ROOT / "docs" / "domains" / "viv" / "viv-digital-twin-worked-example.md"

E_MPA, D, L = 207_000.0, 0.5, 50.0


def _s(ad):
    return 2 * E_MPA * (D / 2) * (ad * D) * (math.pi / L) ** 2


def _rate(fn, ad):
    return fn * 3600.0 / 10 ** (12.164 - 3 * math.log10(_s(ad)))


@pytest.fixture(scope="module")
def ex():
    spec = importlib.util.spec_from_file_location("viv_digital_twin_worked_example", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    sys.modules[spec.name] = module
    spec.loader.exec_module(module)
    return module


def test_noise_free_chain_matches_hand_values(ex):
    out = ex.compute(0.0)
    fn = out["natural_frequency_hz"]
    assert out["lock_in_status"] == "lock-in"
    assert out["current_m_s"] == pytest.approx(6.0 * fn * D, rel=1e-12)
    assert _s(0.4) == pytest.approx(81.72, rel=1e-4)
    assert _s(0.3) == pytest.approx(61.29, rel=1e-4)
    assert 10 ** (12.164 - 3 * math.log10(_s(0.3))) < 1e7  # m = 3 branch
    assert out["predicted_stress_range_mpa"] == pytest.approx(_s(0.4), rel=1e-9)
    assert out["predicted_damage_per_hour"] == pytest.approx(_rate(fn, 0.4), rel=1e-9)
    assert out["measured_damage_per_hour"] == pytest.approx(_rate(fn, 0.3), rel=1e-9)
    assert out["ratio"] == pytest.approx(27 / 64, rel=1e-9)
    assert out["governing_x_m"] == pytest.approx(25.0)
    assert out["held_out_relative_rms_error"] < 1e-12
    assert out["fatigue_life_years"] == pytest.approx(1 / (_rate(fn, 0.3) * 8766), rel=1e-3)


def test_noisy_record_states_reconstruction_error_and_spread(ex):
    clean, noisy = ex.compute(0.0), ex.compute(ex.NOISE_STRAIN)
    # Held-out error = the 26 m gauge's own noise (about 1e-5, 9.4 %) combined
    # with the six-gauge fit's noise at 26 m (about 1.1e-5, 10.7 %): 14.1 %.
    assert noisy["held_out_relative_rms_error"] == pytest.approx(0.14140, rel=1e-3)
    assert noisy["ratio"] == pytest.approx(0.47978, rel=1e-3)
    assert noisy["measured_damage_per_hour"] > clean["measured_damage_per_hour"]
    assert noisy["predicted_damage_per_hour"] == clean["predicted_damage_per_hour"]
    assert "over-predicts" in noisy["verdict"]


@pytest.mark.parametrize("value", [np.int32(0), np.float32(1e-5), 0])
def test_numpy_and_int_noise_accepted(ex, value):
    assert math.isfinite(ex.compute(value)["ratio"])


@pytest.mark.parametrize(
    "value",
    [float("nan"), float("inf"), -1e-6, True, np.bool_(False), None, 1e-5 + 0j, "1e-5",
     np.timedelta64(1, "s"), np.array([1e-5]), np.ma.masked],
)
def test_bad_noise_refused(ex, value):
    with pytest.raises((TypeError, ValueError)):
        ex.compute(value)


def test_page_quotes_example_values(ex):
    text = DOC.read_text(encoding="utf-8")
    clean, noisy = ex.compute(0.0), ex.compute(ex.NOISE_STRAIN)
    for key, fmt in [("natural_frequency_hz", "{:.4f}"), ("predicted_stress_range_mpa", "{:.2f}")]:
        assert fmt.format(clean[key]) in text
    for out in (clean, noisy):
        assert f"{out['measured_damage_per_hour']:.3e}" in text
        assert f"{out['ratio']:.3f}" in text
    assert f"{clean['predicted_damage_per_hour']:.3e}" in text
    assert f"{100 * noisy['held_out_relative_rms_error']:.1f} %" in text
    assert re.search(r"\bsynthetic\b", text, re.IGNORECASE)
    assert "not established" in text


def _parts(ex):
    """Split the noisy held-out error at 26 m into the gauge's noise and the fit's noise."""
    from digitalmodel.subsea.viv_analysis.modal_reconstruction import reconstruct_strain

    fn = ex.compute(0.0)["natural_frequency_hz"]
    clean, _ = ex.synthetic_record(fn, 0.0)
    noisy, _ = ex.synthetic_record(fn, ex.NOISE_STRAIN)
    noise = noisy - clean
    xs = np.asarray(ex.SENSOR_X_M)
    keep = [i for i in range(xs.size) if i not in ex.HELD_OUT]
    (h,) = ex.HELD_OUT
    fit_noise = reconstruct_strain(
        xs[keep], noise[keep], ex.LENGTH_M, ex.DIAMETER_M / 2, ex.FIT_MODES, output_x=xs[[h]]
    ).strain[0]

    def rms(a):
        return float(np.sqrt(np.mean(np.square(a))))

    def phi(x):  # strain shape of each fitted mode; the scale cancels in the gain
        return np.array([math.sin(n * math.pi * x / ex.LENGTH_M) * n**2 for n in ex.FIT_MODES])

    a = np.array([phi(x) for x in xs[keep]])
    gain = float(phi(xs[h]) @ np.linalg.solve(a.T @ a, phi(xs[h])))
    return {
        "own": rms(noise[h]),
        "fit": rms(fit_noise),
        "err": rms(fit_noise - noise[h]),
        "clean_rms": rms(clean[h]),
        "noisy_rms": rms(noisy[h]),
        "gain": gain,
    }


def test_held_out_error_is_gauge_noise_plus_fit_noise(ex):
    p = _parts(ex)
    noisy = ex.compute(ex.NOISE_STRAIN)
    # Hand values (seed 5831): own noise 9.85e-6, fit noise 1.12e-5, gain 1.234.
    assert p["own"] == pytest.approx(9.85e-6, rel=1e-3)
    assert p["fit"] == pytest.approx(1.124e-5, rel=1e-3)
    assert p["gain"] == pytest.approx(1.2343, rel=1e-4)
    assert p["fit"] > p["own"]  # the fit's own error is the larger part
    assert p["err"] / p["noisy_rms"] == pytest.approx(noisy["held_out_relative_rms_error"], rel=1e-9)
    theory = math.sqrt(1 + p["gain"]) * ex.NOISE_STRAIN / p["clean_rms"]
    assert theory == pytest.approx(0.143, abs=5e-4)
    assert 1e-5 / p["clean_rms"] == pytest.approx(0.0957, abs=5e-4)  # not 14.1 %
    text = DOC.read_text(encoding="utf-8")
    assert f"{100 * p['own'] / p['noisy_rms']:.1f} %" in text  # 9.4 %
    assert f"{100 * p['fit'] / p['noisy_rms']:.1f} %" in text  # 10.7 %
    assert f"{p['gain']:.2f}" in text  # 1.23
    assert "noise (1e-5) relative to the RMS strain" not in text


def test_noise_raises_main_ranges_not_small_cycles(ex):
    from digitalmodel.fatigue.rainflow import rainflow_count
    from digitalmodel.subsea.viv_analysis.modal_reconstruction import reconstruct_strain

    clean, noisy = ex.compute(0.0), ex.compute(ex.NOISE_STRAIN)
    fn = clean["natural_frequency_hz"]
    eps, _ = ex.synthetic_record(fn, ex.NOISE_STRAIN)
    fit = reconstruct_strain(ex.SENSOR_X_M, eps, ex.LENGTH_M, ex.DIAMETER_M / 2, ex.FIT_MODES)
    row = fit.strain[int(np.argmin(np.abs(fit.x - noisy["governing_x_m"])))] * E_MPA
    counts = rainflow_count(row)
    s, n = counts["stress_range"].to_numpy(), counts["cycles"].to_numpy()
    main = s > 30.0
    assert n[main].sum() == pytest.approx(100.0)
    assert n[~main].sum() == pytest.approx(364.5)
    # Small cycles: all below 10 MPa (m = 5 branch of curve D), damage share below 1e-6.
    from digitalmodel.subsea.viv_analysis.fatigue import VIVFatigueCalculator

    calc = VIVFatigueCalculator()
    d = np.array([c / calc.calculate_allowable_cycles(float(r), "DNV-D") for r, c in zip(s, n)])
    assert s[~main].max() < 10.0
    assert d[~main].sum() / d.sum() < 1e-6
    cube_mean = (np.sum(n[main] * s[main] ** 3) / n[main].sum()) ** (1 / 3)
    assert cube_mean == pytest.approx(63.975, abs=1e-3)
    rise = noisy["measured_damage_per_hour"] / clean["measured_damage_per_hour"]
    assert (cube_mean / _s(0.3)) ** 3 == pytest.approx(rise, rel=1e-6)
    text = DOC.read_text(encoding="utf-8")
    assert f"{cube_mean:.2f} MPa" in text  # 63.98 MPa
    assert f"{s[main].max():.2f} MPa" in text  # 69.33 MPa
    assert "residual noise adds small rainflow cycles and raises" not in text


@pytest.mark.parametrize("value", [np.int64(0), np.uint8(0), np.int8(0)])
def test_numpy_integer_zero_noise_is_the_clean_case(ex, value):
    assert ex.compute(value)["ratio"] == pytest.approx(27 / 64, rel=1e-9)


@pytest.mark.parametrize("bad", ["nan_sample", "missing_gauge"])
def test_held_out_error_refuses_nan_and_missing_gauge(ex, bad):
    from digitalmodel.subsea.viv_analysis.modal_reconstruction import held_out_strain_error

    eps, _ = ex.synthetic_record(ex.compute(0.0)["natural_frequency_hz"], ex.NOISE_STRAIN)
    if bad == "nan_sample":
        eps[0, 7] = np.nan
    else:
        eps[ex.HELD_OUT[0], :] = np.nan  # the whole 26 m channel is missing
    with pytest.raises(ValueError):
        held_out_strain_error(ex.SENSOR_X_M, eps, ex.HELD_OUT, ex.LENGTH_M, ex.DIAMETER_M / 2, ex.FIT_MODES)
