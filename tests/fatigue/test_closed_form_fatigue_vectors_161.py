"""Run the fatigue engines against closed-form literature vectors (#161).

The vectors in ``tests/fixtures/test_vectors/fatigue/closed_form_fatigue.yaml`` are the
narrow-band Rayleigh damage rate (Miles 1954; Bendat 1964), the Wirsching-Light wide-band
factor (1980), the moments of a band-limited white-noise PSD, the Palmgren-Miner sum on a
one- and two-slope Basquin curve, and the DNV-RP-C203 thickness correction, evaluated at
chosen inputs with Python ``math``. They were not taken from digitalmodel, so each assertion
compares the engine with an outside formula (comparator class: closed-form).
"""

from __future__ import annotations

import math
from pathlib import Path

import numpy as np
import pandas as pd
import pytest
import yaml
from pylife.materiallaws.woehlercurve import WoehlerCurve

from digitalmodel.fatigue.damage import design_life_check, miner_damage, thickness_correction
from digitalmodel.fatigue.spectral_fatigue import (
    SpectralMoments,
    compute_spectral_moments,
    narrow_band_damage,
    wirsching_light_damage,
)

FIXTURE = (Path(__file__).resolve().parents[1]
           / "fixtures/test_vectors/fatigue/closed_form_fatigue.yaml")
DATA = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
VECTORS = DATA["worked_examples"]


def _by_prefix(prefix: str) -> list[dict]:
    selected = [v for v in VECTORS if v["id"].startswith(prefix)]
    assert selected, f"no vectors with prefix {prefix}"
    return selected


def _close(actual, vector: dict, key: str) -> None:
    expected = vector["outputs"][key]
    absolute = (vector.get("absolute_tolerance") or {}).get(key)
    assert vector["tolerance_kind"] == "relative"
    if absolute is not None:
        ok = math.isclose(actual, expected, rel_tol=0.0, abs_tol=absolute)
    else:
        ok = math.isclose(actual, expected, rel_tol=vector["tolerance"], abs_tol=0.0)
    assert ok, f"{vector['id']} {key}: engine {actual!r}, formula {expected!r}"


def _moments(vector: dict) -> SpectralMoments:
    i = vector["inputs"]
    return SpectralMoments(m0=i["m0"], m1=0.0, m2=i["m2"], m4=i["m4"])


NARROW = _by_prefix("miles1954_narrow_band_")
WL = _by_prefix("wirschinglight1980_lambda_")
WHITE = _by_prefix("bandlimited_white_noise_moments_")
MINER = _by_prefix("miner1945_histogram_")
THICK = _by_prefix("dnvrpc203_thickness_")


def test_fixture_holds_ten_traceable_records():
    assert DATA["source_type"] == "literature"
    assert len(VECTORS) == 10
    assert len({v["id"] for v in VECTORS}) == 10
    assert len(NARROW) + len(WL) + len(WHITE) + len(MINER) + len(THICK) == 10
    for v in VECTORS:
        assert v["use_as_test"] is True
        for field in ("source", "source_section", "formula", "inputs", "input_units",
                      "outputs", "output_units", "tolerance", "tolerance_basis"):
            assert v.get(field), f"{v['id']} lacks {field}"
        assert set(v["outputs"]) == set(v["output_units"]), v["id"]
        assert set(v["inputs"]) == set(v["input_units"]), v["id"]


@pytest.mark.parametrize("vector", NARROW, ids=lambda v: v["id"])
def test_narrow_band_damage_matches_rayleigh_closed_form(vector):
    i = vector["inputs"]
    result = narrow_band_damage(_moments(vector), i["sn_slope"], i["sn_intercept_log10"])
    moments = _moments(vector)
    _close(result.damage_rate, vector, "damage_rate")
    _close(result.damage_per_year, vector, "damage_per_year")
    _close(moments.nu_0, vector, "nu_0")
    _close(result.peak_rate, vector, "peak_rate")
    _close(result.bandwidth_parameter, vector, "bandwidth_parameter")
    _close(result.equivalent_stress_range, vector, "equivalent_stress_range")


@pytest.mark.parametrize("vector", NARROW, ids=lambda v: v["id"])
def test_narrow_band_vector_is_rayleigh_moment_without_engine(vector):
    """E[S^m] of a Rayleigh range of scale 2 sigma: check the stored rate by a second route."""
    i, o = vector["inputs"], vector["outputs"]
    sigma, m = math.sqrt(i["m0"]), i["sn_slope"]
    # Range S = 2 R, R Rayleigh(sigma): E[S^m] = 2^m (sqrt(2) sigma)^m Gamma(1 + m/2).
    e_sm = 2.0 ** m * (math.sqrt(2.0) * sigma) ** m * math.gamma(1.0 + m / 2.0)
    assert math.isclose(o["damage_rate"], o["nu_0"] * e_sm / 10.0 ** i["sn_intercept_log10"],
                        rel_tol=1e-12)
    if o["bandwidth_parameter"] == 0.0:
        # Spectral line: the equivalent range is the m-th root of E[S^m].
        assert math.isclose(o["equivalent_stress_range"], e_sm ** (1.0 / m), rel_tol=1e-12)


@pytest.mark.parametrize("vector", WL, ids=lambda v: v["id"])
def test_wirsching_light_damage_matches_closed_form(vector):
    i = vector["inputs"]
    moments = _moments(vector)
    nb = narrow_band_damage(moments, i["sn_slope"], i["sn_intercept_log10"])
    wl = wirsching_light_damage(moments, i["sn_slope"], i["sn_intercept_log10"])
    _close(wl.bandwidth_parameter, vector, "bandwidth_parameter")
    _close(wl.damage_rate / nb.damage_rate, vector, "wl_lambda")
    _close(wl.damage_rate, vector, "damage_rate")
    _close(wl.equivalent_stress_range, vector, "equivalent_stress_range")
    assert f"lambda={vector['outputs']['wl_lambda']:.4f}" in wl.method


def test_wirsching_light_is_narrow_band_for_a_spectral_line():
    """epsilon = 0 gives lambda = 1 for any slope (boundary of the published fit)."""
    line = NARROW[0]
    i = line["inputs"]
    for slope in (3.0, 4.0, 5.0):
        nb = narrow_band_damage(_moments(line), slope, i["sn_intercept_log10"])
        wl = wirsching_light_damage(_moments(line), slope, i["sn_intercept_log10"])
        assert math.isclose(wl.damage_rate, nb.damage_rate, rel_tol=1e-12)


@pytest.mark.parametrize("vector", WHITE, ids=lambda v: v["id"])
def test_spectral_moments_of_band_limited_white_noise(vector):
    i = vector["inputs"]
    f = np.linspace(i["f1"], i["f2"], i["n_points"])
    moments = compute_spectral_moments(f, np.full_like(f, i["S0"]))
    for key in ("m0", "m1", "m2", "m4"):
        _close(getattr(moments, key), vector, key)


def _curve(vector: dict) -> WoehlerCurve:
    i = vector["inputs"]
    return WoehlerCurve(pd.Series({k: i[k] for k in ("SD", "ND", "k_1", "k_2")}))


def _histogram(vector: dict) -> pd.DataFrame:
    i = vector["inputs"]
    return pd.DataFrame({"stress_range": i["stress_range"], "cycles": i["cycles"]})


@pytest.mark.parametrize("vector", MINER, ids=lambda v: v["id"])
def test_miner_sum_matches_closed_form(vector):
    result = miner_damage(_histogram(vector), _curve(vector))
    expected = vector["outputs"]["allowable_cycles"]
    for actual, formula in zip(result["allowable_cycles"].tolist(), expected, strict=True):
        assert math.isclose(actual, formula, rel_tol=vector["tolerance"]), vector["id"]
    _close(result.attrs["total_damage"], vector, "total_damage")


@pytest.mark.parametrize("vector", MINER, ids=lambda v: v["id"])
def test_design_life_check_matches_closed_form(vector):
    check = design_life_check(_histogram(vector), _curve(vector),
                              target_years=vector["inputs"]["target_years"])
    _close(check["years_to_failure"], vector, "years_to_failure")
    _close(check["life_factor"], vector, "life_factor")
    _close(check["damage"], vector, "design_life_damage")
    assert check["pass_fail"] == ("PASS" if vector["outputs"]["life_factor"] >= 1.0 else "FAIL")


def test_two_slope_vector_uses_both_slopes():
    """The two-slope vector has bins on both sides of the knee, so k_2 is exercised."""
    vector = MINER[1]
    i = vector["inputs"]
    assert i["k_1"] != i["k_2"]
    assert min(i["stress_range"]) < i["SD"] < max(i["stress_range"])


@pytest.mark.parametrize("vector", THICK, ids=lambda v: v["id"])
def test_thickness_correction_matches_closed_form(vector):
    i = vector["inputs"]
    corrected = thickness_correction(np.array(i["stress_range"]), i["t_actual"], i["t_ref"], i["k"])
    expected = vector["outputs"]["corrected_stress_range"]
    for actual, formula in zip(corrected.tolist(), expected, strict=True):
        assert math.isclose(actual, formula, rel_tol=vector["tolerance"]), vector["id"]
    _close(expected[0] / i["stress_range"][0], vector, "thickness_factor")


def test_thickness_at_or_below_reference_is_not_corrected():
    i = THICK[0]["inputs"]
    stresses = np.array(i["stress_range"])
    for t in (i["t_ref"] / 2.0, i["t_ref"]):
        np.testing.assert_array_equal(thickness_correction(stresses, t, i["t_ref"], i["k"]), stresses)
