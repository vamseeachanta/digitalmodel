"""Directional (mean-wave-direction sector) Hs-Tp fits of the held NDBC rows (#7287).

Comparators: the pair count of each sector is the column sum of the row's
committed ``wave_direction`` table in ``data/wave_scatter/data.json``; the Hs
quantiles of a sector fit are compared with that sector's empirical
quantiles, read from the held hourly series. No published directional
coefficient set for these buoys and years is held. Misfits and refusals are
recorded as they are.
"""
import json
from datetime import datetime, timedelta
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.data_systems import wave_scatter
from digitalmodel.parametrics.case_spec import CaseSpecError, hs_tp_conditional_quantile
from digitalmodel.parametrics.hs_tp_fit import (
    HELD_DIRECTION, HELD_SERIES, fit_hs_tp_record, fit_wave_scatter_row,
)

HS, TP = "environment.wave.hs_m", "environment.wave.tp_s"
DATA = Path(__file__).resolve().parents[2] / "data" / "wave_scatter" / "data.json"
ROWS = ("ndbc-44008-2019-2023", "ndbc-42002-2019-2023", "ndbc-44008-2015-2018")
ALL = [30.0 * k for k in range(12)]


def _table(row_id):
    record = next(r for r in json.loads(DATA.read_text())["records"] if r["id"] == row_id)
    return record["wave_direction"]


def _fit(row, sectors, months=None):
    return fit_wave_scatter_row(row, hs_path=HS, tp_path=TP, sectors=sectors, months=months)


def _q(fit):
    return {q["probability"]: q for q in fit["diagnostics"]["hs_quantiles"]}


@pytest.mark.parametrize("row", ROWS)
def test_all_sectors_together_hold_every_hour_of_the_committed_direction_table(row):
    table = _table(row)
    diag = _fit(row, ALL)["diagnostics"]
    assert diag["n_pairs"] == table["valid_hours"]
    assert diag["missing_direction_hours"] == table["missing_direction_hours"]


@pytest.mark.parametrize("row,centre", [
    ("ndbc-44008-2019-2023", 0.0), ("ndbc-44008-2019-2023", 180.0),
    ("ndbc-44008-2019-2023", 330.0), ("ndbc-42002-2019-2023", 120.0),
    ("ndbc-42002-2019-2023", 150.0), ("ndbc-44008-2015-2018", 90.0),
])
def test_sector_pair_count_equals_its_column_of_the_committed_table(row, centre):
    table = _table(row)
    column = table["sector_centres_deg"].index(centre)
    assert _fit(row, [centre])["diagnostics"]["n_pairs"] == sum(c[column] for c in table["counts"])


def test_sector_fit_names_its_sectors_and_what_it_does_not_establish():
    diag = _fit("ndbc-44008-2019-2023", [120, 90])["diagnostics"]
    assert diag["sectors_deg"] == [90.0, 120.0]
    assert diag["n_pairs"] == 5301 + 4845
    assert diag["direction_basis"] == "mean_wave_direction_mwd_from_true_north"
    assert diag["direction_source"].endswith("ndbc_44008_2019_2023_hourly_mwd.csv")
    assert diag["row_id"] == "ndbc-44008-2019-2023"
    texts = diag["not_established"]
    assert "whole sea state" not in " ".join(texts)
    assert "at the dominant wave period (DPD)" in diag["direction_definition"]
    assert "clockwise from true north" in diag["direction_definition"]
    assert "season: the fit pools all months" in texts
    assert not any(t.startswith("wave direction") for t in texts)
    assert any(t.startswith("direction: sectors centred on 90, 120 degrees only") for t in texts)


def test_44008_2019_2023_every_sector_within_5_percent_at_50_90_and_99_percent():
    for centre in ALL:
        q = _q(_fit("ndbc-44008-2019-2023", [centre]))
        for p in (0.5, 0.9, 0.99):
            assert q[p]["model_m"] == pytest.approx(q[p]["record_m"], rel=0.05), (centre, p)


def test_sector_quantiles_are_those_of_the_sector_hours():
    hs = {r["time_utc"]: r for r in wave_scatter.read_hourly(wave_scatter.NDBC_44008_2019_2023)}
    mwd = wave_scatter.read_hourly_direction(wave_scatter.NDBC_44008_2019_2023_MWD)
    # Sector 180 holds 165 <= MWD < 195 degrees.
    sector = np.array([hs[d["time_utc"]]["hs_m"] for d in mwd
                       if d["mwd_deg"] is not None and 165.0 <= d["mwd_deg"] < 195.0])
    fit = _fit("ndbc-44008-2019-2023", [180])
    q = _q(fit)
    assert sector.size == 6542
    fitted = hs_tp_conditional_quantile(fit["model"], 0.97, 0.5)[0]
    assert fitted / np.quantile(sector, 0.97) - 1 == pytest.approx(-0.0566, abs=0.0001)
    fragment = DATA.parents[2] / "changelog.d/7287-directional-hs-tp-fit.md"
    release = fragment if fragment.exists() else DATA.parents[2] / "CHANGELOG.md"
    assert "Every sector of NDBC 44008 2019-2023 holds its Hs quantiles at 50 %, 90 % and 99 %" in (
        release.read_text(encoding="utf-8"))
    assert q[0.5]["record_m"] == pytest.approx(float(np.quantile(sector, 0.5)))
    assert q[0.5]["record_m"] == pytest.approx(1.36, abs=0.005)


def test_42002_sector_120_misfits_and_is_recorded_as_such():
    # The 3-parameter Weibull does not describe this sector: the model median is
    # more than 10 % under the record's and the 99 % quantile more than 20 % over.
    q = _q(_fit("ndbc-42002-2019-2023", [120]))
    assert q[0.5]["model_m"] / q[0.5]["record_m"] - 1 < -0.10
    assert q[0.99]["model_m"] / q[0.99]["record_m"] - 1 > 0.20


@pytest.mark.parametrize("row,centre,message", [
    ("ndbc-42002-2019-2023", 210, "fitted sigma is not positive"),
    ("ndbc-42002-2019-2023", 240, "2 Hs bins hold at least 50 pairs"),
    ("ndbc-42002-2019-2023", 270, "0 Hs bins hold at least 50 pairs"),
    ("ndbc-44008-2015-2018", 210, "fitted sigma is not positive"),
    # Each of sectors 150 and 180 fits alone; pooled, sigma(h) turns negative.
    ("ndbc-44008-2019-2023", (150, 180), "fitted sigma is not positive at Hs 11.57 m"),
])
def test_sectors_too_thin_or_ill_fitted_are_refused(row, centre, message):
    with pytest.raises(CaseSpecError, match=message):
        _fit(row, list(centre) if isinstance(centre, tuple) else [centre])


def test_season_and_sector_together_select_the_hours_of_both():
    hs = {r["time_utc"]: r for r in wave_scatter.read_hourly(wave_scatter.NDBC_44008_2019_2023)}
    mwd = wave_scatter.read_hourly_direction(wave_scatter.NDBC_44008_2019_2023_MWD)
    expected = sum(1 for d in mwd if d["mwd_deg"] is not None and d["time_utc"].month in (12, 1, 2)
                   and hs[d["time_utc"]]["tp_s"] is not None
                   and 75.0 <= d["mwd_deg"] < 105.0)
    diag = _fit("ndbc-44008-2019-2023", [90], months=(12, 1, 2))["diagnostics"]
    assert diag["n_pairs"] == expected
    assert diag["months"] == [1, 2, 12] and diag["sectors_deg"] == [90.0]
    texts = diag["not_established"]
    assert any(t.startswith("season: months 1, 2, 12 only") for t in texts)
    assert not any(t.startswith(("wave direction", "season: the fit pools")) for t in texts)


def test_rows_with_a_direction_series_are_the_rows_with_a_direction_table():
    with_table = {r["id"] for r in json.loads(DATA.read_text())["records"] if r.get("wave_direction")}
    assert set(HELD_DIRECTION) == with_table
    assert set(HELD_DIRECTION) <= set(HELD_SERIES)


@pytest.mark.parametrize("sectors", [[15], [360], [True], [90, 90], ["90"], [], "90", 90, [float("nan")]])
def test_bad_sectors_are_refused(sectors):
    with pytest.raises(CaseSpecError, match="sectors must be distinct sector centres"):
        _fit("ndbc-44008-2019-2023", sectors)


def test_row_without_a_direction_series_is_refused():
    with pytest.raises(CaseSpecError, match="no held hourly direction series"):
        _fit("ndbc-44008-1999-2007", [0])


def test_record_fit_refuses_sectors_without_a_direction_file():
    with pytest.raises(CaseSpecError, match="sectors need a direction_path"):
        fit_hs_tp_record(wave_scatter.NDBC_44008_2019_2023, hs_path=HS, tp_path=TP, sectors=[0])


def test_direction_file_of_other_hours_is_refused():
    with pytest.raises(CaseSpecError, match="direction file hours differ"):
        fit_hs_tp_record(wave_scatter.NDBC_44008_2019_2023, hs_path=HS, tp_path=TP, sectors=[0],
                         direction_path=wave_scatter.NDBC_44008_2015_2018_MWD)


@pytest.mark.parametrize("bad", [999, -1, 361, np.nan, np.inf, "duplicate"])
def test_bad_direction_cannot_qualify_the_third_bin(tmp_path, bad):
    # Three synthetic bins of 50 hours. The last bin has only 49 valid
    # observations in the selected sector. A repeated timestamp used to
    # assign the last direction to both rows, moving the 180-degree row.
    waves, directions = tmp_path / "waves.csv", tmp_path / "directions.csv"
    rows, headings = ["time_utc,hs_m,tp_s"], ["time_utc,mwd_deg"]
    duplicate = bad == "duplicate"
    centre = 0 if duplicate else 270
    for i in range(150):
        hour = 149 if duplicate and i == 148 else i
        stamp = datetime(2023, 1, 1) + timedelta(hours=hour)
        deg = centre
        if i == 148:
            deg = 180 if duplicate else bad
        rows.append(f"{stamp:%Y-%m-%dT%H:%M:%SZ},{0.5 + 0.5 * (i // 50)},{5 + i // 50 + i % 2}")
        headings.append(f"{stamp:%Y-%m-%dT%H:%M:%SZ},{deg}")
    waves.write_text("\n".join(rows))
    directions.write_text("\n".join(headings))
    with pytest.raises(CaseSpecError, match="duplicate" if duplicate else "direction"):
        fit_hs_tp_record(waves, hs_path=HS, tp_path=TP, direction_path=directions, sectors=[centre])
