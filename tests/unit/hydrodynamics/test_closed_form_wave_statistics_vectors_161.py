"""Run the wave-spectrum and wave-statistics engines against closed-form literature vectors (#161).

The vectors in ``tests/fixtures/test_vectors/metocean_diffraction/closed_form_wave_statistics.yaml``
are the Pierson-Moskowitz spectrum (Pierson and Moskowitz 1964, Hs-Tp form) with its analytic
moments and periods, the Rayleigh wave-height distribution (Longuet-Higgins 1952) and the
narrow-band largest maximum (Cartwright and Longuet-Higgins 1956), evaluated at chosen inputs.
They were not taken from digitalmodel, so each assertion compares the engine with an outside
formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.hydrodynamics.wave_spectra import WaveSpectra
from digitalmodel.orcawave.motion_statistics import (
    ResponseSpectrum,
    rayleigh_exceedance,
    rayleigh_quantile,
    short_term_statistics,
)
from digitalmodel.orcawave.wave_spectrum import pierson_moskowitz

FIXTURE = (Path(__file__).resolve().parents[2]
           / "fixtures/test_vectors/metocean_diffraction/closed_form_wave_statistics.yaml")
VECTORS = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))["worked_examples"]
EULER_GAMMA = 0.5772156649015329


def _by_prefix(prefix: str) -> list[dict]:
    selected = [v for v in VECTORS if v["id"].startswith(prefix)]
    assert selected, f"no vectors with prefix {prefix}"
    return selected


def _close(actual: float, vector: dict, key: str, rel_tol: float | None = None) -> None:
    expected = vector["outputs"][key]
    assert vector["tolerance_kind"] == "relative"
    tol = vector["tolerance"] if rel_tol is None else rel_tol
    assert math.isclose(actual, expected, rel_tol=tol, abs_tol=0.0), (
        f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}")


PERIODS = _by_prefix("piersonmoskowitz1964_periods_")
DENSITY = _by_prefix("piersonmoskowitz1964_density_")
EXCEEDANCE = _by_prefix("longuethiggins1952_exceedance_")
QUANTILE = _by_prefix("longuethiggins1952_quantile_")
MAXIMA = _by_prefix("cartwright1956_maxima_")


def test_fixture_holds_ten_traceable_records():
    assert len(VECTORS) == 10
    assert len({v["id"] for v in VECTORS}) == 10
    assert len(PERIODS) + len(DENSITY) + len(EXCEEDANCE) + len(QUANTILE) + len(MAXIMA) == 10
    for v in VECTORS:
        assert v["use_as_test"] is True
        assert v["source"] and v["source_version"] and v["source_section"]
        assert v["tolerance_basis"]
        assert set(v["input_units"]) == set(v["inputs"])
        assert set(v["output_units"]) == set(v["outputs"])


@pytest.mark.parametrize("vector", PERIODS, ids=lambda v: v["id"])
def test_stored_periods_follow_the_pm_ratios(vector):
    """Check the stored periods against the Gamma-function ratios, independently of the engine."""
    i, o = vector["inputs"], vector["outputs"]
    tp = i["Tp"]
    assert math.isclose(o["Hs"], i["Hs"], rel_tol=1e-12)
    assert math.isclose(o["Tz"], tp * (5.0 * math.pi / 4.0) ** -0.25, rel_tol=1e-12)
    assert math.isclose(o["T1"], tp / (1.25**0.25 * math.gamma(0.75)), rel_tol=1e-12)
    assert math.isclose(o["Te"], tp * math.gamma(1.25) / 1.25**0.25, rel_tol=1e-12)
    # Ordering for an omega^-5 tail: Tz < T1 < Te < Tp.
    assert o["Tz"] < o["T1"] < o["Te"] < tp


@pytest.mark.parametrize("vector", PERIODS, ids=lambda v: v["id"])
def test_engine_pm_periods_match_analytic_moments(vector):
    i = vector["inputs"]
    omega_p = 2.0 * math.pi / i["Tp"]
    ws = WaveSpectra()
    omega, s = ws.pierson_moskowitz(
        i["Hs"], i["Tp"], freq_min=i["freq_min"],
        freq_max=i["freq_max_over_omega_p"] * omega_p, n_points=i["n_points"])
    stats = ws.spectrum_statistics(omega, s)
    _close(stats["Hs_m"], vector, "Hs", rel_tol=1e-12)
    _close(stats["Tz_s"], vector, "Tz")
    _close(2.0 * math.pi * stats["m0"] / stats["m1"], vector, "T1")
    _close(stats["Te_s"], vector, "Te")


@pytest.mark.parametrize("vector", DENSITY, ids=lambda v: v["id"])
def test_engine_pm_density_matches_closed_form(vector):
    i, o = vector["inputs"], vector["outputs"]
    omega_p = 2.0 * math.pi / i["Tp"]
    assert math.isclose(o["omega"], i["omega_over_omega_p"] * omega_p, rel_tol=1e-15)
    # m0 of the full spectrum is Hs^2/16; the stored density is the same shape at one point.
    density = pierson_moskowitz(np.array([o["omega"]]), i["Hs"], i["Tp"])
    _close(float(density[0]), vector, "S")


@pytest.mark.parametrize("vector", EXCEEDANCE, ids=lambda v: v["id"])
def test_engine_rayleigh_height_exceedance(vector):
    i = vector["inputs"]
    assert math.isclose(vector["outputs"]["P_exceed"], math.exp(-2.0 * (i["h"] / i["Hs"]) ** 2),
                        rel_tol=1e-12)
    # Crest amplitude h/2 against sigma = sqrt(m0) = Hs/4.
    _close(rayleigh_exceedance(0.5 * i["h"], 0.25 * i["Hs"]), vector, "P_exceed")


@pytest.mark.parametrize("vector", QUANTILE, ids=lambda v: v["id"])
def test_engine_rayleigh_height_quantile(vector):
    i = vector["inputs"]
    height = 2.0 * rayleigh_quantile(i["P_exceed"], 0.25 * i["Hs"])
    _close(height, vector, "h")
    # Round trip through the exceedance probability.
    assert math.isclose(rayleigh_exceedance(0.5 * height, 0.25 * i["Hs"]), i["P_exceed"],
                        rel_tol=1e-12)


@pytest.mark.parametrize("vector", MAXIMA, ids=lambda v: v["id"])
def test_stored_maxima_follow_from_the_moments(vector):
    i, o = vector["inputs"], vector["outputs"]
    assert math.isclose(i["m2"] ** 2, i["m0"] * i["m4"], rel_tol=1e-12), "narrow band, epsilon = 0"
    assert math.isclose(o["N"] * o["Tz"], i["duration"], rel_tol=1e-12)
    sigma = math.sqrt(i["m0"])
    assert math.isclose(o["expected_maximum"],
                        o["most_probable_maximum"] + EULER_GAMMA * sigma**2 / o["most_probable_maximum"],
                        rel_tol=1e-12)


@pytest.mark.parametrize("vector", MAXIMA, ids=lambda v: v["id"])
def test_engine_short_term_maxima_match_closed_form(vector):
    i = vector["inputs"]
    response = ResponseSpectrum(frequencies=[0.0], spectral_density=[0.0],
                                m0=i["m0"], m2=i["m2"], m4=i["m4"])
    stats = short_term_statistics(response, duration_s=i["duration"])
    _close(stats.mean_zero_crossing_period, vector, "Tz")
    _close(stats.most_probable_maximum, vector, "most_probable_maximum")
    _close(stats.expected_maximum, vector, "expected_maximum")
    _close(stats.significant_double_amplitude, vector, "significant_double_amplitude")
