"""Source pairing and input domains of the sector Hs-Tp fit (follow-up to #7794).

Comparator: ``wave_scatter.direction_distribution``, which builds the
committed ``wave_direction`` tables, refuses an MWD file of another record.
The sector fit must refuse the same files before it filters any hour, so a
direction file from NDBC 44008 cannot be fitted with heights and periods of
NDBC 42002. Of the 43,824 shared hours, 623 hold 44008 MWD where 42002 holds
no Hs/Tp pair (counted below from the held series).
"""
from datetime import datetime, timedelta, timezone

import numpy as np
import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics.case_spec import CaseSpecError
from digitalmodel.parametrics.hs_tp_fit import fit_hs_tp_joint_model, fit_hs_tp_record

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"


def test_direction_file_of_another_buoy_is_refused_before_filtering():
    rows = wave_scatter.read_hourly(wave_scatter.NDBC_42002_2019_2023)
    other = wave_scatter.read_hourly_direction(wave_scatter.NDBC_44008_2019_2023_MWD)
    assert len(rows) == len(other) == 43824
    orphans = sum(1 for r, d in zip(rows, other)
                  if (r["hs_m"] is None or r["tp_s"] is None) and d["mwd_deg"] is not None)
    assert orphans == 623
    with pytest.raises(ValueError, match="MWD without Hs and Tp"):
        wave_scatter.direction_distribution(rows, other)
    # Before the fix the fitter accepted 2,221 pairs in the refused 270-degree sector.
    with pytest.raises(CaseSpecError, match="MWD without Hs and Tp"):
        fit_hs_tp_record(wave_scatter.NDBC_42002_2019_2023, hs_path=HS, tp_path=TP,
                         direction_path=wave_scatter.NDBC_44008_2019_2023_MWD, sectors=[270])


def test_the_matching_direction_file_still_refuses_the_thin_270_sector():
    with pytest.raises(CaseSpecError, match="0 Hs bins hold at least 50 pairs"):
        fit_hs_tp_record(wave_scatter.NDBC_42002_2019_2023, hs_path=HS, tp_path=TP,
                         direction_path=wave_scatter.NDBC_42002_2019_2023_MWD, sectors=[270])


def _write(tmp_path, blank_hs_at=None, mwd=lambda i: 270):
    waves, directions = tmp_path / "waves.csv", tmp_path / "directions.csv"
    rows, headings = ["time_utc,hs_m,tp_s"], ["time_utc,mwd_deg"]
    for i in range(151):
        stamp = f"{datetime(2023, 1, 1) + timedelta(hours=i):%Y-%m-%dT%H:%M:%SZ}"
        hs = "" if i == blank_hs_at else f"{0.5 + 0.5 * min(i // 50, 2)}"
        rows.append(f"{stamp},{hs},{5 + min(i // 50, 2) + i % 2}")
        headings.append(f"{stamp},{mwd(i)}")
    waves.write_text("\n".join(rows))
    directions.write_text("\n".join(headings))
    return waves, directions


def test_one_hour_with_mwd_but_no_hs_refuses_the_fit(tmp_path):
    waves, directions = _write(tmp_path)
    fit = fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                           sectors=[270])
    assert fit["diagnostics"]["n_pairs"] == 151
    waves, directions = _write(tmp_path, blank_hs_at=150)
    with pytest.raises(CaseSpecError, match="MWD without Hs and Tp"):
        fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                         sectors=[270])


def test_a_fully_blank_direction_column_counts_every_hour_missing(tmp_path):
    waves, directions = _write(tmp_path, mwd=lambda i: "")
    with pytest.raises(CaseSpecError, match="no hour holds both Hs and Tp in sectors"):
        fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                         sectors=[270])
    fit = fit_hs_tp_record(waves, hs_path=HS, tp_path=TP)
    assert fit["diagnostics"]["n_pairs"] == 151


def test_a_missing_direction_column_is_refused(tmp_path):
    waves, directions = _write(tmp_path)
    directions.write_text("\n".join(line.split(",")[0] for line in
                                    directions.read_text().splitlines()))
    with pytest.raises(KeyError):
        fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                         sectors=[270])


def _hours(n):
    start = datetime(2023, 1, 1, tzinfo=timezone.utc)
    return [start + timedelta(hours=i) for i in range(n)]


@pytest.mark.parametrize("bad", [
    np.nan, np.inf, -0.5, 360.5, True, np.bool_(True), np.timedelta64(90, "s"),
    np.datetime64("2023-01-01"), 90 + 0j, "90", np.ma.masked,
])
def test_shared_pairing_check_refuses_bad_directions(bad):
    hours = _hours(2)
    rows = [{"time_utc": h, "hs_m": 1.0, "tp_s": 6.0} for h in hours]
    directions = [{"time_utc": hours[0], "mwd_deg": 90.0}, {"time_utc": hours[1], "mwd_deg": bad}]
    with pytest.raises((TypeError, ValueError), match="direction at"):
        wave_scatter.paired_direction_hours(rows, directions)


@pytest.mark.parametrize("field", ["hs_m", "tp_s"])
@pytest.mark.parametrize("bad", [np.nan, -1.0, True, np.timedelta64(1, "s"), "1.0",
                                 1 + 0j, np.ma.masked])
def test_shared_pairing_check_refuses_bad_heights_and_periods(field, bad):
    hours = _hours(1)
    row = {"time_utc": hours[0], "hs_m": 1.0, "tp_s": 6.0}
    row[field] = bad
    with pytest.raises((TypeError, ValueError), match=f"{field} at"):
        wave_scatter.paired_direction_hours([row], [{"time_utc": hours[0], "mwd_deg": 90.0}])


def test_shared_pairing_check_takes_the_catalogue_domain_zero_hs_but_not_zero_tp():
    # record_summary counts Hs 0 m (validate.non_negative) and needs Tp above zero.
    hour = _hours(1)[0]
    direction = [{"time_utc": hour, "mwd_deg": 90.0}]
    row = {"time_utc": hour, "hs_m": 0.0, "tp_s": 6.0}
    assert wave_scatter.paired_direction_hours([row], direction) == [(row, 90.0)]
    with pytest.raises(ValueError, match="tp_s at"):
        wave_scatter.paired_direction_hours([dict(row, tp_s=0.0)], direction)


def test_shared_pairing_check_accepts_numpy_integers_and_refuses_repeats():
    hours = _hours(2)
    rows = [{"time_utc": h, "hs_m": np.int64(1), "tp_s": np.int32(6)} for h in hours]
    directions = [{"time_utc": hours[0], "mwd_deg": np.int64(360)},
                  {"time_utc": hours[1], "mwd_deg": None}]
    paired = wave_scatter.paired_direction_hours(rows, directions)
    assert [deg for _, deg in paired] == [360.0, None]
    repeated = [dict(rows[0]), dict(rows[0])]
    with pytest.raises(ValueError, match="duplicate direction timestamp"):
        wave_scatter.paired_direction_hours(repeated, [{"time_utc": hours[0], "mwd_deg": 1.0}] * 2)
    with pytest.raises(ValueError, match="duplicate direction timestamp"):
        wave_scatter.direction_distribution(repeated,
                                            [{"time_utc": hours[0], "mwd_deg": 1.0}] * 2)


# --- Scalar and array inputs of the fit (digitalmodel.common.validate) ---

H = [0.5] * 50 + [1.0] * 50 + [1.5] * 50
T = [5.0 + i % 2 + i // 50 for i in range(150)]


def _joint(**kwargs):
    return fit_hs_tp_joint_model(H, T, hs_path=HS, tp_path=TP, **kwargs)


def test_numpy_integer_controls_give_the_same_fit_as_python_ones():
    # Heights 1, 2 and 3 m, so a 1 m bin holds each group of 50.
    def fit(**kwargs):
        return fit_hs_tp_joint_model([2 * h for h in H], T, hs_path=HS, tp_path=TP, **kwargs)

    base = fit(bin_width_m=1, min_bin_count=50, lower_tail_join_probability=0.25)
    numpy = fit(bin_width_m=np.int64(1), min_bin_count=np.int64(50),
                lower_tail_join_probability=np.float64(0.25))
    assert numpy["model"] == base["model"]
    assert numpy["diagnostics"]["min_bin_count"] == 50
    assert type(numpy["diagnostics"]["min_bin_count"]) is int


BAD_SCALARS = [True, np.bool_(True), np.nan, np.inf, None, np.timedelta64(1, "s"),
               np.datetime64("2023-01-01"), 1 + 0j, "1", np.ma.masked]


@pytest.mark.parametrize("bad", BAD_SCALARS + [0, -1])
def test_bad_bin_width_is_refused(bad):
    with pytest.raises(CaseSpecError, match="bin_width_m"):
        _joint(bin_width_m=bad)


@pytest.mark.parametrize("bad", BAD_SCALARS + [1, 50.0, np.float64(50)])
def test_bad_min_bin_count_is_refused(bad):
    with pytest.raises(CaseSpecError, match="min_bin_count"):
        _joint(min_bin_count=bad)


@pytest.mark.parametrize("bad", [b for b in BAD_SCALARS if b is not None] + [0.0, 1.0])
def test_bad_lower_tail_join_probability_is_refused(bad):
    # None means no lower tail, so it is not among the refused values.
    with pytest.raises(CaseSpecError, match="lower_tail_join_probability"):
        _joint(lower_tail_join_probability=bad)


@pytest.mark.parametrize("bad", [
    H[:-1] + [np.nan], H[:-1] + [True], np.ma.array(H, mask=[True] + [False] * 149),
    np.array([int(2 * v) for v in H], dtype="timedelta64[s]"), [str(v) for v in H], np.array(H) + 0j,
])
def test_bad_heights_are_refused(bad):
    with pytest.raises(CaseSpecError, match="hs and tp must be finite"):
        fit_hs_tp_joint_model(bad, T, hs_path=HS, tp_path=TP)


def test_record_fit_takes_numpy_integer_months_and_sectors_and_refuses_bad_ones(tmp_path):
    waves, directions = _write(tmp_path)
    base = fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                            sectors=[270], months=[1])
    numpy = fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                             sectors=[np.int64(270)], months=[np.int64(1)])
    assert numpy["model"] == base["model"]
    assert numpy["diagnostics"]["months"] == [1]
    assert numpy["diagnostics"]["sectors_deg"] == [270.0]
    for bad in BAD_SCALARS + [1.5, 13]:
        with pytest.raises(CaseSpecError, match="months"):
            fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, months=[bad])
    for bad in BAD_SCALARS + [15, 360]:
        with pytest.raises(CaseSpecError, match="sectors"):
            fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions,
                             sectors=[bad])
