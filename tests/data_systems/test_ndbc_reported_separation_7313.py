"""NDBC's reported separation frequency (Sep_Freq) from realtime spectral files (#7313).

NDBC's measurement descriptions page states that ``Sep_Freq`` "is the frequency
that separates wind waves (WWH, WWP, WWD) from swell waves (SWH, SWP, SWD)" and
that NDBC "inserts the value 9.999 if Sep_Freq is missing"
(https://www.ndbc.noaa.gov/faq/measdes.shtml, section "Spectral Wave Data",
read 27 Dec 2026).

Comparators:
- cited figure: the Sep_Freq column and densities of the held excerpt of
  ``44008.data_spec``, read back value by value;
- cited figure, negative: NDBC's SwH and WWH in the held excerpt of
  ``44008.spec`` for the paired observation. Splitting the printed (0.001 m2/Hz)
  densities at the reported Sep_Freq does not reproduce them in every observation;
  the counts below record that outcome, they do not hide it.
"""

from __future__ import annotations

from datetime import datetime, timedelta

import pytest

from digitalmodel.data_systems import spectral_partition
from digitalmodel.data_systems.spectral_partition import (
    NDBC_44008_DATA_SPEC_20261227,
    NDBC_44008_SPEC_20261227,
    compare_reported_split,
    read_ndbc_data_spec,
    read_ndbc_swden,
    NDBC_44008_SWDEN_20230101,
)


def _centres():
    return read_ndbc_swden(NDBC_44008_SWDEN_20230101)["centres_hz"]


def test_reads_reported_separation_frequency_per_record():
    spectra = read_ndbc_data_spec(NDBC_44008_DATA_SPEC_20261227, centres_hz=_centres())
    records = spectra["records"]
    assert len(records) == 24
    first = records[0]
    assert first["time_utc"] == "2026-12-27T15:50:00Z"
    assert first["separation_frequency_hz"] == pytest.approx(0.250)
    # 0.030 (0.063), 0.074 (0.068), 0.118 (0.073) as printed in the first row
    assert first["density_m2_per_hz"][6:9] == pytest.approx([0.030, 0.074, 0.118])
    assert len(first["density_m2_per_hz"]) == 46
    assert spectra["centres_hz"][0] == pytest.approx(0.0325)


def test_missing_separation_frequency_is_none():
    records = read_ndbc_data_spec(NDBC_44008_DATA_SPEC_20261227,
                                  centres_hz=_centres())["records"]
    missing = [r for r in records if r["separation_frequency_hz"] is None]
    assert [r["time_utc"] for r in missing] == ["2026-12-27T13:20:00Z"]


def test_refuses_nan_printed_frequency(tmp_path):
    header, first = NDBC_44008_DATA_SPEC_20261227.read_text().splitlines()[:2]
    path = tmp_path / "missing.data_spec"
    path.write_text(header + "\n" + first.replace("(0.120)", "(NaN)"), encoding="utf-8")
    with pytest.raises(ValueError, match="printed frequency"):
        read_ndbc_data_spec(path, centres_hz=_centres())


def test_refuses_centres_that_do_not_match_the_printed_frequencies():
    centres = _centres()
    centres[3] += 0.002
    with pytest.raises(ValueError, match="frequency"):
        read_ndbc_data_spec(NDBC_44008_DATA_SPEC_20261227, centres_hz=centres)


def test_split_at_reported_frequency_against_reported_swh_wwh():
    spectra = read_ndbc_data_spec(NDBC_44008_DATA_SPEC_20261227, centres_hz=_centres())
    result = compare_reported_split(spectra, NDBC_44008_SPEC_20261227,
                                    spec_lag_minutes=10)
    # 24 spectral rows; the 13:20 row has no Sep_Freq; 23 pair with a 10 min earlier summary row
    times = [datetime.fromisoformat(r["time_utc"]) for r in spectra["records"]]
    assert all(a - b == timedelta(minutes=30) for a, b in zip(times, times[1:]))
    assert times[0] - times[-1] == timedelta(hours=11, minutes=30)
    assert result["paired"] == 23
    assert f"{result['paired']} paired half-hourly observations" in " ".join(
        spectral_partition.__doc__.split())
    assert result["unpaired_times_utc"] == ["2026-12-27T13:20:00Z"]
    assert result["matched_at_print_step"] == {"WVHT": MATCH_WVHT, "SwH": MATCH_SWH,
                                               "WWH": MATCH_WWH}
    assert result["status"] == "not_reproduced"
    # 08:20 row, Sep_Freq 0.141 Hz: the computed wind sea is 0.2 m under NDBC's WWH
    row = next(r for r in result["rows"] if r["time_utc"] == "2026-12-27T08:20:00Z")
    assert row["separation_frequency_hz"] == pytest.approx(0.141)
    assert row["computed_m"]["WWH"] == pytest.approx(1.387, abs=5e-4)
    assert row["reported_m"] == {"WVHT": 2.1, "SwH": 1.4, "WWH": 1.6}


def test_swell_and_wind_sea_conserve_total_at_reported_frequency():
    spectra = read_ndbc_data_spec(NDBC_44008_DATA_SPEC_20261227, centres_hz=_centres())
    result = compare_reported_split(spectra, NDBC_44008_SPEC_20261227,
                                    spec_lag_minutes=10)
    for row in result["rows"]:
        c = row["computed_m"]
        assert c["SwH"] ** 2 + c["WWH"] ** 2 == pytest.approx(c["WVHT"] ** 2, rel=1e-12)


# Paired observations (of 23) whose computed value equals NDBC's at the 0.1 m print step
MATCH_WVHT = 17
MATCH_SWH = 18
MATCH_WWH = 14
