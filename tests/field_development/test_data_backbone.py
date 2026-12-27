# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""Offline production client contract and field development calculations."""

import math
import sys
from datetime import date
from datetime import datetime as _datetime
from types import ModuleType, SimpleNamespace
from unittest.mock import Mock

import numpy as np
import pandas as pd
import pytest

from digitalmodel.field_development.benchmarks import SubseaProject
from digitalmodel.field_development.data_backbone import (
    BasinSuccess,
    FieldHistory,
    FieldMetadata,
    OilMonth,
    TypeCurvePoint,
    basin_success_rates,
    bsee_tie_in_points,
    build_type_curves,
    field_histories,
    fit_profile,
    load_production,
    select_analogs,
)
from digitalmodel.field_development.subsea_architecture import (
    ManifoldCandidate,
    PlanarPoint,
    optimize_manifold,
)


def frame(*rows):
    """The oil subset of the unified ProductionResult.data frame."""
    return pd.DataFrame(
        rows, columns=["region", "field_name", "year", "month", "oil_bbl", "source"]
    )


def test_unified_client_to_analog_profile(monkeypatch):
    """Published Norne saleable net oil from Nov 1997 through Dec 1998.

    Norwegian Offshore Directorate, field 43778, development and production
    tables at https://factpages.sodir.no/en/field/pageview/all/43778
    Volumes below are million Sm3. One petroleum barrel is 0.158987294928 m3.
    """
    volumes = [
        0.130015, 0.285250, 0.504915, 0.033946, 0.351866, 0.503186, 0.624036,
        0.593037, 0.635097, 0.613600, 0.617733, 0.493366, 0.735953, 0.608938,
    ]
    bbl = 1e6 / 0.158987294928
    months = pd.date_range("1997-11", periods=len(volumes), freq="MS")
    data = frame(
        *[
            ("ncs", "NORNE", d.year, d.month, oil * bbl, "sodir")
            for d, oil in zip(months, volumes, strict=True)
        ]
    )
    query = SimpleNamespace(regions=["ncs"], fields=["NORNE"], end="1998-12")
    production = ModuleType("worldenergydata.production")
    production.UnifiedProductionClient = Mock()
    client = production.UnifiedProductionClient.return_value
    client.query.return_value = SimpleNamespace(data=data)
    monkeypatch.setitem(sys.modules, "worldenergydata.production", production)

    inventory = [FieldMetadata("ncs", "Norne", "Norwegian Sea", 380)]
    histories = load_production(query, inventory)
    client.query.assert_called_once_with(query)
    matches = select_analogs(
        histories, basin="Norwegian Sea", water_depth_m=400, target_peak_bopd=150000
    )
    assert [h.field.field_name for h in matches] == ["Norne"]
    assert matches[0].months[0].source == "sodir"
    curve = build_type_curves(matches)["Norwegian Sea", "300-800m"]
    assert curve[0].median_bopd == pytest.approx(0.130015 * bbl / 30)
    profile = fit_profile(curve)
    assert profile.ramp_duration_days == 365.25
    assert profile.plateau_rate_bbl_per_day == pytest.approx(0.735953 * bbl / 30)
    assert profile.rate_at_time(13 * 365.25 / 12) == pytest.approx(0.608938 * bbl / 31)


def test_unavailable_provider_is_distinct_from_empty_production(monkeypatch):
    monkeypatch.setitem(sys.modules, "worldenergydata.production", None)
    query = SimpleNamespace(regions=["gom"])
    with pytest.raises(ModuleNotFoundError, match="worldenergydata"):
        load_production(query, [])
    client = Mock()
    client.query.side_effect = KeyError("unknown region")
    with pytest.raises(KeyError, match="unknown region"):
        load_production(query, [], client=client)


def test_analogs_and_concepts_are_scoped_to_fields():
    inventory = [
        FieldMetadata("gom", "A", "West", 800),
        FieldMetadata("gom", "B", "West", 1200),
        FieldMetadata("ncs", "A", "East", 800),
        FieldMetadata("gom", "C", "West", 1500),
        FieldMetadata("gom", "D", "West", 1000),
    ]
    projects = [
        SubseaProject(" a ", region="GOM", concept_type="Spar"),
        SubseaProject("A", region="ncs", concept_type="FPSO"),
        SubseaProject("B", concept_type="TLP"),
    ]
    data = frame(
        ("gom", "A", 2020, 1, 3100, "bsee"),
        ("gom", "B", 2020, 2, 2900 * 2, "bsee"),
        ("ncs", "A", 2020, 1, 3100, "sodir"),
        ("gom", "C", 2020, 1, 3100, "bsee"),
        ("gom", "D", 2020, 1, 0, "bsee"),
        ("gom", "other", 2020, 1, 3100, "bsee"),
    )
    client = Mock()
    client.query.return_value = SimpleNamespace(data=data)
    histories = load_production(
        SimpleNamespace(regions=["gom", "ncs"]),
        inventory,
        projects=projects,
        client=client,
    )
    assert [h.concept_type for h in histories] == ["Spar", None, "FPSO", None, None]
    matches = select_analogs(
        histories, basin="West", water_depth_m=850, target_peak_bopd=180
    )
    assert [h.field.field_name for h in matches] == ["B", "A"]
    assert matches[0].peak_bopd == 200
    assert set(build_type_curves(histories)) == {
        ("West", "800-1500m"),
        ("West", "1500m+"),
        ("East", "800-1500m"),
    }


def test_type_curve_uses_field_age_calendar_gaps_and_measured_zeros():
    fields = [FieldMetadata("texas", name, "Basin", None) for name in ("A", "B", "C")]
    data = frame(
        ("texas", "A", 2021, 3, 0, "rrc"),
        ("texas", "A", 2020, 11, 0, "rrc"),
        ("texas", "A", 2020, 12, 310, "rrc"),
        ("texas", "A", 2021, 1, math.nan, "rrc"),
        ("texas", "B", 2024, 2, 870, "rrc"),
        ("texas", "B", 2024, 5, 310, "rrc"),
        ("texas", "C", 2019, 4, 3000, "rrc"),
        ("texas", "C", 2019, 5, 620, "rrc"),
    )
    curves = build_type_curves(field_histories(data, fields))
    assert curves["Basin", "onshore"] == (
        TypeCurvePoint(0, 30, 3),
        TypeCurvePoint(1, 20, 1),
        TypeCurvePoint(3, 5, 2),
    )


def test_decline_fit_uses_elapsed_days_from_plateau_and_excludes_shut_ins():
    curve = [
        TypeCurvePoint(age, rate, 1)
        for age, rate in [(0, 50), (1, 100), (2, 100), (3, 50), (4, 0), (5, 12.5)]
    ]
    profile = fit_profile(curve)
    days = 365.25 / 12
    assert profile.decline_rate_per_day == pytest.approx(math.log(2) / days)
    assert profile.rate_at_time(4 * days) == pytest.approx(25)
    # One month each of ramp and plateau followed by one half-life.
    expected = days * (50 + 100 + 50 / math.log(2))
    assert profile.cumulative_production(3 * days) == pytest.approx(expected)


@pytest.mark.parametrize("rates", [[], [10], [10, 20], [10, 10, 0]])
def test_decline_requires_a_measurable_tail(rates):
    with pytest.raises(ValueError):
        fit_profile([TypeCurvePoint(i, rate, 1) for i, rate in enumerate(rates)])


@pytest.mark.parametrize("age, rate", [(0, 80), (-1, 80), (1, math.nan), (1, -10)])
def test_invalid_curve_is_rejected_before_fitting(age, rate):
    with pytest.raises(ValueError, match="curve"):
        fit_profile([TypeCurvePoint(0, 100, 1), TypeCurvePoint(age, rate, 1)])


def test_success_counts_fields_once_and_separates_missing_from_zero():
    fields = [FieldMetadata("gom", name, "West", 120) for name in "ABC"]
    fields.append(FieldMetadata("gom", "D", "East", 100))
    data = frame(
        ("gom", "A", 2023, 1, 0, "bsee"),
        ("gom", "A", 2023, 2, 280, "bsee"),
        ("gom", "B", 2023, 1, 0, "bsee"),
        ("gom", "C", 2023, 1, math.nan, "bsee"),
    )
    results = basin_success_rates(field_histories(data, fields), minimum_peak_bopd=10)
    assert results["West"] == BasinSuccess(1, 2, 1)
    assert results["West"].rate == 0.5
    assert results["East"].rate is None
    assert results["East"].missing == 1
    assert build_type_curves(field_histories(frame(), fields)) == {}


@pytest.mark.parametrize("source", ["bsee_mock", "cnloer_fixture", "synthetic"])
def test_reject_synthetic_adapter_data(source):
    data = frame(("gom", "A", 2023, 1, 310, source))
    with pytest.raises(ValueError, match="synthetic"):
        field_histories(data, [FieldMetadata("gom", "A", "West", 100)])


@pytest.mark.parametrize("oil", [math.inf, -1, True])
def test_reject_invalid_production(oil):
    data = frame(("gom", "A", 2023, 1, oil, "bsee"))
    with pytest.raises(ValueError, match="oil_bbl"):
        field_histories(data, [FieldMetadata("gom", "A", "West", 100)])


@pytest.mark.parametrize("value", [math.nan, math.inf, -1, True])
def test_reject_invalid_screening_inputs(value):
    with pytest.raises(ValueError, match="water_depth_m"):
        FieldMetadata("gom", "A", "West", value)
    with pytest.raises(ValueError, match="peak"):
        basin_success_rates([], minimum_peak_bopd=value)
    with pytest.raises(ValueError, match="peak"):
        select_analogs([], basin="West", water_depth_m=100, target_peak_bopd=value)


def test_reject_duplicate_history_and_ambiguous_joins():
    field = FieldMetadata("gom", "A", "West", 100)
    row = ("gom", "a", 2023, 1, 310, "bsee")
    with pytest.raises(ValueError, match="duplicate field-month"):
        field_histories(frame(row, row), [field])
    with pytest.raises(ValueError, match="duplicate field"):
        field_histories(frame(row), [field, field])
    with pytest.raises(ValueError, match="conflicting SubseaIQ"):
        projects = [
            SubseaProject("A", region="gom", concept_type=t) for t in ("Spar", "TLP")
        ]
        field_histories(frame(row), [field], projects=projects)


def test_bsee_platform_and_permitted_pipeline_feed_subsea_architecture():
    platforms = [
        SimpleNamespace(
            structure_key="AA_1_1", is_active=True, longitude=-88, latitude=28
        ),
        SimpleNamespace(
            structure_key="AA_1_2", is_active=True, longitude=None, latitude=28
        ),
        SimpleNamespace(is_active=False),
    ]
    permits = [
        SimpleNamespace(segment_num="7", is_active=True),
        SimpleNamespace(segment_num="8", is_active=False),
    ]
    locations = [
        SimpleNamespace(segment_num=n, point_num=0, longitude=-87, latitude=27)
        for n in ("7", "8", "9")
    ]
    # Synthetic projection and wells, all in the same test frame.
    points = bsee_tie_in_points(
        platforms, permits, locations, project_m=lambda lon, lat: (lon + 90, lat - 25)
    )
    assert points == (
        PlanarPoint("pipeline:7:0", (3, 2), "m"),
        PlanarPoint("platform:AA_1_1", (2, 3), "m"),
    )
    wells = [PlanarPoint("well", (0, 0), "m")]
    candidates = [ManifoldCandidate("manifold", (2, 0), "m", "test")]
    results = [optimize_manifold(wells, host, candidates) for host in points]
    assert [r.objective for r in results] == pytest.approx([2 + math.sqrt(5), 5])


def test_bsee_rejects_invalid_coordinates_and_duplicate_endpoints():
    platform = SimpleNamespace(
        structure_key="AA_1_1", is_active=True, longitude=-88, latitude=128
    )
    with pytest.raises(ValueError, match="geographic"):
        bsee_tie_in_points([platform], [], [], project_m=Mock())
    platform.latitude = 28
    with pytest.raises(ValueError, match="duplicate"):
        bsee_tie_in_points(
            [platform, platform], [], [], project_m=Mock(return_value=(0, 0))
        )


def _history(name, *samples):
    return FieldHistory(FieldMetadata("gom", name, "West", 100),
                        tuple(OilMonth(date(2024, m, 1), q, "example") for m, q in samples), None)


def test_duplicate_fields_cannot_bias_statistics():
    rows = [_history("A", (1, 1000)), _history("B", (1, 200)), _history(" a ", (2, 1000))]
    with pytest.raises(ValueError, match="duplicate"):
        basin_success_rates(rows, minimum_peak_bopd=900)
    with pytest.raises(ValueError, match="duplicate"):
        build_type_curves(rows)


@pytest.mark.parametrize("flag", ["False", math.nan])
def test_activity_must_be_confirmed(flag):
    p = SimpleNamespace(is_active=flag, structure_key="P", segment_num=7, point_num=1,
                        longitude=-88, latitude=28)
    assert bsee_tie_in_points([p], [p], [p], project_m=lambda x, y: (x, y)) == ()


def test_missing_rate_cannot_hide_peak():
    history = _history("A", (1, math.nan), (2, 1000))
    assert history.peak_bopd == 1000
    assert basin_success_rates([history], minimum_peak_bopd=900)["West"].rate == 1


@pytest.mark.parametrize("year,month", [(2024, True), (True, 2)])
def test_boolean_calendar_refused(year, month):
    with pytest.raises(ValueError, match="year|month"):
        field_histories(frame(("gom", "A", year, month, 31000, "bsee")),
                        [FieldMetadata("gom", "A", "West", 100)])


def test_direct_history_is_chronological():
    curves = build_type_curves([_history("A", (2, 800), (1, 1000))])
    assert next(iter(curves.values())) == (TypeCurvePoint(0, 1000, 1), TypeCurvePoint(1, 800, 1))
    with pytest.raises(ValueError, match="duplicate"):
        _history("A", (1, 800), (1, 1000))


@pytest.mark.parametrize("a,b,expected", [(np.int16(30000), np.int16(32000), 31000),
                                          (np.float16(40000), np.float16(60000), 50000)])
def test_median_uses_wide_arithmetic(a, b, expected):
    curves = build_type_curves([_history("A", (1, a)), _history("B", (1, b))])
    assert next(iter(curves.values()))[0].median_bopd == expected


def test_nearest_peak_with_half_precision_target():
    a, b = _history("A", (1, 100000)), _history("B", (1, 80000))
    assert select_analogs([a, b], basin="West", water_depth_m=100,
                          target_peak_bopd=np.float16(50000)) == [b, a]


def test_half_precision_ages_preserve_yearly_decline():
    profile = fit_profile([TypeCurvePoint(np.float16(t), np.float16(q), 1)
                           for t, q in [(0, 30000), (12, 15000)]])
    assert profile.decline_rate_per_day == pytest.approx(math.log(2) / 365.25)
    assert profile.rate_at_time(365.25) == pytest.approx(15000)


def test_unsigned_peak_errors_do_not_wrap():
    a, b = _history("A", (1, np.uint16(1000))), _history("B", (1, np.uint16(30000)))
    # Absolute errors are 49000 and 20000 bopd. Unsigned subtraction reverses them.
    assert select_analogs([a, b], basin="West", water_depth_m=100,
                          target_peak_bopd=np.uint16(50000)) == [b, a]


# --- Follow-up to #8845 (after-merge read) ---------------------------------



def test_mixed_date_and_datetime_months_keep_calendar_order():
    field = FieldMetadata("gom", "A", "West", 100)
    history = FieldHistory(field, (
        OilMonth(_datetime(2024, 2, 1), 3000, "observed"),
        OilMonth(date(2024, 1, 1), 1000, "observed"),
    ), None)
    assert [m.bopd for m in history.months] == [1000.0, 3000.0]
    (curve,) = build_type_curves([history]).values()
    assert [(p.age_months, p.median_bopd) for p in curve] == [(0, 1000.0), (1, 3000.0)]


def test_date_and_datetime_in_one_month_are_duplicates():
    field = FieldMetadata("gom", "A", "West", 100)
    with pytest.raises(ValueError, match="duplicate"):
        FieldHistory(field, (OilMonth(date(2024, 1, 1), 1000, "observed"),
                             OilMonth(_datetime(2024, 1, 1), 900, "observed")), None)


def test_all_missing_rates_leave_no_observation():
    field = FieldMetadata("gom", "A", "West", 100)
    history = FieldHistory(field, tuple(OilMonth(date(2024, m, 1), math.nan, "observed")
                                        for m in (1, 2)), None)
    assert history.months == () and history.peak_bopd is None


@pytest.mark.parametrize("months, concept", [
    ((SimpleNamespace(start=date(2024, 1, 1), bopd=1.0),), None),
    ((None,), None),
    ((), 5),
    ((), True),
])
def test_history_parts_must_have_their_types(months, concept):
    with pytest.raises(ValueError):
        FieldHistory(FieldMetadata("gom", "A", "West", 100), months, concept)


# --- Round 2 of the follow-up to #8845 -------------------------------------


@pytest.mark.parametrize("concept", [math.nan, np.float64("nan"), 5, np.int32(5),
                                     True, np.bool_(True), "", "   ", "-", None])
def test_non_text_or_blank_project_concept_counts_as_missing(concept):
    from digitalmodel.field_development.benchmarks import load_projects

    data = pd.DataFrame([("gom", "A", 2024, 1, 3100.0, "bsee")],
                        columns=["region", "field_name", "year", "month",
                                 "oil_bbl", "source"])
    projects = load_projects([dict(name="A", region="gom", concept_type=concept)])
    (history,) = field_histories(data, [FieldMetadata("gom", "A", "West", 100)],
                                 projects=projects)
    assert history.concept_type is None
    assert history.peak_bopd == 100.0  # 3100 bbl over 31 days


def test_blank_concept_cell_from_a_frame_counts_as_missing():
    from digitalmodel.field_development.benchmarks import load_projects

    import io

    # A blank CSV cell reads as NaN, which is truthy.
    records = pd.read_csv(io.StringIO("name,region,concept_type\nA,gom,\nB,gom,TLP\n"),
                          ).to_dict("records")
    data = pd.DataFrame([("gom", n, 2024, 1, 3100.0, "bsee") for n in "AB"],
                        columns=["region", "field_name", "year", "month",
                                 "oil_bbl", "source"])
    fields = [FieldMetadata("gom", n, "West", 100) for n in "AB"]
    a, b = field_histories(data, fields, projects=load_projects(records))
    assert (a.concept_type, b.concept_type) == (None, "TLP")


def test_months_given_as_an_iterator_are_kept():
    field = FieldMetadata("gom", "A", "West", 100)
    history = FieldHistory(field, iter([OilMonth(date(2024, 1, 1), 3000, "observed")]),
                           None)
    assert history.peak_bopd == 3000.0
