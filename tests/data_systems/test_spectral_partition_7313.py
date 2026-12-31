"""Wind-sea and swell heights from NDBC spectral density files (#7313).

Comparators, strongest first:
- cited figure: NDBC's reported WVHT for the same hour (the held stdmet
  extract ``ndbc_44008_2023_hourly.csv.gz``) equals 4 sqrt(m0) summed from the
  spectral file (NDBC, "How are significant wave height ... calculated?",
  https://www.ndbc.noaa.gov/faq/wavecalc.shtml);
- hand case: two bands of known density and width;
- conservation: Hs_swell^2 + Hs_wind_sea^2 equals Hs_total^2.
"""

from __future__ import annotations

import csv
import gzip
import math

import pytest

from digitalmodel.data_systems.spectral_partition import (
    NDBC_44008_SWDEN_20230101,
    ndbc_band_edges,
    partition_heights,
    read_ndbc_swden,
)
from digitalmodel.data_systems.wave_scatter import NDBC_44008_2023


def test_band_edges_are_contiguous_about_each_centre():
    # 0.0325 +/- 0.0025, then 0.0375 +/- 0.0025, then 0.045 +/- 0.005
    edges = ndbc_band_edges([0.0325, 0.0375, 0.045], first_lower_edge_hz=0.030)
    assert edges == pytest.approx([0.030, 0.035, 0.040, 0.050], abs=1e-12)


def test_band_edges_refuse_a_centre_outside_its_band():
    with pytest.raises(ValueError, match="centre"):
        ndbc_band_edges([0.0325, 0.034], first_lower_edge_hz=0.030)


def test_hand_case_two_bands():
    # Band 1: 0.05-0.07 Hz, S = 2.0 m2/Hz -> m0 = 0.04 m2
    # Band 2: 0.07-0.25 Hz, S = 0.5 m2/Hz -> m0 = 0.09 m2
    result = partition_heights([0.06, 0.16], [2.0, 0.5], separation_frequency_hz=0.10,
                               edges_hz=[0.05, 0.07, 0.25])
    assert result["hs_swell_m"] == pytest.approx(0.8, abs=1e-12)  # 4 sqrt(0.04)
    assert result["hs_wind_sea_m"] == pytest.approx(1.2, abs=1e-12)  # 4 sqrt(0.09)
    assert result["hs_total_m"] == pytest.approx(4 * math.sqrt(0.13), abs=1e-12)
    assert result["tp_swell_s"] == pytest.approx(1 / 0.06)
    assert result["tp_wind_sea_s"] == pytest.approx(1 / 0.16)


@pytest.mark.parametrize("field, frequency", [("centres_hz", 0.15), ("density_m2_per_hz", 0.14)])
@pytest.mark.parametrize("bad", [math.nan, math.inf, -math.inf])
def test_partition_refuses_nonfinite_band_data(field, frequency, bad):
    spectra = read_ndbc_swden(NDBC_44008_SWDEN_20230101)
    centres = spectra["centres_hz"]
    density = spectra["records"][0]["density_m2_per_hz"]
    values = centres if field == "centres_hz" else density
    values[centres.index(frequency)] = bad
    with pytest.raises(ValueError, match=field):
        partition_heights(centres, density, separation_frequency_hz=0.10,
                          edges_hz=spectra["edges_hz"])


def test_missing_header_centre_cannot_disappear_during_noise_filtering(tmp_path):
    path = tmp_path / "missing.txt"
    path.write_text("#YY MM DD hh mm .0325 nan\n2023 01 01 00 10 1.00 2.00\n", encoding="utf-8")
    with pytest.raises(ValueError, match="centres_hz"):
        read_ndbc_swden(path)


def test_partition_refuses_unmeasured_peaks():
    with pytest.raises(ValueError, match="density"):
        partition_heights([0.06, 0.16], [math.nan, math.nan],
                          separation_frequency_hz=0.10, edges_hz=[0.05, 0.07, 0.25])


def test_excluded_noise_band_alone_does_not_establish_calm_water(tmp_path):
    path = tmp_path / "noise.txt"
    path.write_text("#YY MM DD hh mm .0200\n2023 01 01 00 10 0.00\n", encoding="utf-8")
    spectra = read_ndbc_swden(path)
    with pytest.raises(ValueError, match="at least one band"):
        partition_heights(spectra["centres_hz"], spectra["records"][0]["density_m2_per_hz"],
                          separation_frequency_hz=0.10, edges_hz=spectra["edges_hz"])
    # A measured band exactly at the split belongs to wind sea. Swell can be empty.
    result = partition_heights([0.10], [1.0], separation_frequency_hz=0.10,
                               edges_hz=[0.08, 0.12])
    assert result["hs_swell_m"] == 0.0 and result["tp_swell_s"] is None
    assert result["hs_wind_sea_m"] == pytest.approx(0.8)


@pytest.mark.parametrize("edges", [
    [0.05, 0.17, 0.15], [0.05, 0.07, 0.07], [0.05, 0.06, 0.25],
    [0.05, 0.17, 0.25], [0.05, math.nan, 0.25], [0.05, 0.07, math.inf],
])
def test_partition_requires_finite_edges_bracketing_each_centre(edges):
    with pytest.raises(ValueError, match="edges_hz"):
        partition_heights([0.06, 0.16], [2.0, 0.5], separation_frequency_hz=0.05,
                          edges_hz=edges)


def _held_wvht():
    with gzip.open(NDBC_44008_2023, "rt", encoding="utf-8", newline="") as handle:
        return {r["time_utc"]: float(r["wvht_m"]) for r in csv.DictReader(handle)
                if r["wvht_m"]}


def test_ndbc_44008_spectra_reproduce_reported_wvht():
    held = _held_wvht()
    spectra = read_ndbc_swden(NDBC_44008_SWDEN_20230101)
    compared = 0
    for record in spectra["records"]:
        if not record["time_utc"].endswith(":10:00Z"):
            continue  # stdmet 2023 wave values come from the :10 record
        hour = record["time_utc"][:14] + "00:00Z"
        result = partition_heights(spectra["centres_hz"], record["density_m2_per_hz"],
                                   separation_frequency_hz=0.10,
                                   edges_hz=spectra["edges_hz"])
        # WVHT is printed to 0.01 m and the densities to 0.01 m2/Hz, so the
        # rebuilt value may sit one hundredth of a metre off after rounding.
        assert round(result["hs_total_m"], 2) == pytest.approx(held[hour], abs=0.0101), hour
        compared += 1
    assert compared == 24


def test_partition_conserves_variance():
    spectra = read_ndbc_swden(NDBC_44008_SWDEN_20230101)
    record = spectra["records"][0]
    assert record["time_utc"] == "2023-01-01T00:10:00Z"
    result = partition_heights(spectra["centres_hz"], record["density_m2_per_hz"],
                               separation_frequency_hz=0.10, edges_hz=spectra["edges_hz"])
    assert result["hs_swell_m"] ** 2 + result["hs_wind_sea_m"] ** 2 == pytest.approx(
        result["hs_total_m"] ** 2, rel=1e-12)
    assert result["separation_basis"] == "caller_frequency"
    # 0.0200 Hz band lies below NDBC's summation range and is left out
    assert spectra["centres_hz"][0] == pytest.approx(0.0325)
    assert spectra["excluded_centres_hz"] == pytest.approx([0.02])


def test_historical_sum_ends_at_ndbc_upper_centre(tmp_path):
    # NDBC wavecalc (module source) ends at 0.485 Hz. Only 2 * 0.02 m² counts.
    path = tmp_path / "swden"
    path.write_text("#YY MM DD hh mm .485 .505\n2023 01 01 00 00 2 8\n")
    data = read_ndbc_swden(path, first_lower_edge_hz=0.475)
    result = partition_heights(data["centres_hz"], data["records"][0]["density_m2_per_hz"],
                               separation_frequency_hz=0.1, edges_hz=data["edges_hz"])
    assert result["hs_total_m"] == pytest.approx(0.8)
    assert result["tp_total_s"] == pytest.approx(1 / 0.485)
    assert data["excluded_centres_hz"] == [0.505]


@pytest.mark.parametrize("field, bad", [
    ("centres_hz", [True]), ("centres_hz", None), ("centres_hz", ["0.1"]),
    ("density_m2_per_hz", [True]), ("density_m2_per_hz", [None]),
    ("density_m2_per_hz", None), ("edges_hz", [False, 0.12]),
    ("edges_hz", [-0.01, 0.12]), ("edges_hz", None),
    ("separation_frequency_hz", True), ("separation_frequency_hz", math.inf),
    ("separation_frequency_hz", None), ("separation_frequency_hz", "0.1"),
])
def test_invalid_partition_inputs(field, bad):
    args = dict(centres_hz=[0.1], density_m2_per_hz=[1], edges_hz=[0.08, 0.12],
                separation_frequency_hz=0.1)
    if field == "centres_hz" and bad == [True]:
        args["edges_hz"] = [0.08, 1.92]  # True passes the bracket test as 1 Hz.
    args[field] = bad
    with pytest.raises(ValueError, match=field):
        partition_heights(**args)


@pytest.mark.parametrize("centres, lower", [
    ([True], 0.03), (["0.0325"], 0.03), (None, 0.03), ([0.0325], False), ([0.0325], -0.03),
])
def test_invalid_edge_inputs(centres, lower):
    with pytest.raises(ValueError, match="centres_hz|first_lower_edge_hz"):
        ndbc_band_edges(centres, lower)


@pytest.mark.parametrize("density", ["nan", "-2"])
def test_invalid_historical_density(tmp_path, density):
    path = tmp_path / "swden"
    path.write_text(f"#YY MM DD hh mm .0325\n2023 01 01 00 10 {density}\n")
    with pytest.raises(ValueError, match="density"):
        read_ndbc_swden(path)
