"""Unconfirmed library S-N curves refuse on every path (#5886 review, #5621).

The library refuses an unconfirmed curve by its record's ``unconfirmed`` text.
That text is lost when a row leaves the library through ``summary_table()``
or through ``sn_library_api.SNCurve``, so these tests check that the export
paths keep it and the calculation boundaries refuse a withdrawn curve id even
when it is gone.
"""

import pytest

from digitalmodel.fatigue.sn_library import (
    SNCurveRecord,
    UnconfirmedSNCurveError,
    get_catalog,
    get_library_curve,
    summary_table,
)
from digitalmodel.fatigue.sn_library_api import SNCurve, calculate_endurance

#: Every withdrawn library row: 6 API RP 2A + 1 BS 7608 + 7 ASME VIII-2 + 8 ISO + 8 ABS.
WITHDRAWN = sorted(
    [f"API-RP-2A:{cls}:air" for cls in ["X", "X'", "E", "ET", "K", "K2"]]
    + ["BS7608:S1:free_corrosion"]
    + [f"ISO19902:T{i}:seawater_cp" for i in range(1, 9)]
    + [f"ABS:{cls}:{env}" for cls in "ACDG" for env in ("air", "seawater_cp")]
    + [
        f"ASME-VIII:{cls}:air"
        for cls in [
            "Ferritic-110", "Ferritic-130", "Austenitic-110", "Austenitic-160",
            "Welded-63", "Welded-40", "Bolting-110",
        ]
    ]
)


def _record(curve_id: str) -> SNCurveRecord:
    return next(c for c in get_catalog().curves if c.curve_id == curve_id)


def test_withdrawn_set_is_complete():
    assert len(WITHDRAWN) == 30
    assert sorted(c.curve_id for c in get_catalog().curves if c.unconfirmed) == WITHDRAWN


@pytest.mark.parametrize("curve_id", WITHDRAWN)
def test_summary_table_row_keeps_the_refusal(curve_id):
    row = next(r for r in summary_table() if r["curve_id"] == curve_id)
    assert row["unconfirmed"] == _record(curve_id).unconfirmed
    with pytest.raises(UnconfirmedSNCurveError):
        SNCurveRecord(**row).cycles(100.0)


@pytest.mark.parametrize("curve_id", WITHDRAWN)
def test_record_rebuilt_without_the_flag_refuses_by_id(curve_id):
    fields = _record(curve_id).model_dump()
    fields["unconfirmed"] = None
    with pytest.raises(UnconfirmedSNCurveError, match="withdrawn library curve"):
        SNCurveRecord(**fields).cycles(100.0)


@pytest.mark.parametrize("curve_id", WITHDRAWN)
def test_api_curve_from_record_dump_refuses(curve_id):
    curve = SNCurve(**_record(curve_id).model_dump())
    with pytest.raises(UnconfirmedSNCurveError):
        calculate_endurance(curve, 100.0)


@pytest.mark.parametrize("curve_id", WITHDRAWN)
def test_api_curve_without_the_flag_refuses_by_id(curve_id):
    rec = _record(curve_id)
    curve = SNCurve(
        curve_id=rec.curve_id, standard=rec.standard, m1=rec.m1,
        log_a1=rec.log_a1, knee_point=rec.n_transition,
        endurance_limit=rec.endurance_limit,
    )
    with pytest.raises(UnconfirmedSNCurveError, match="withdrawn library curve"):
        calculate_endurance(curve, 100.0)


def test_checked_record_with_its_own_id_still_runs():
    # Same constants as ASME-VIII:Ferritic-110:air, under a distinct id, as a
    # user would pass after checking a curve against the held edition.
    # By hand: N = 10**13.60 / 100**3.5 = 10**(13.60 - 7.00) = 10**6.60
    #            = 3,981,071.7 cycles.
    fields = _record("ASME-VIII:Ferritic-110:air").model_dump()
    fields.update(curve_id="USER:checked-ferritic:air", unconfirmed=None)
    assert SNCurveRecord(**fields).cycles(100.0) == pytest.approx(3_981_071.7, rel=1e-6)
    curve = SNCurve(**fields)
    assert calculate_endurance(curve, 100.0) == pytest.approx(3_981_071.7, rel=1e-6)


def test_confirmed_library_curve_still_runs_through_both_paths():
    # DNV-RP-C203 D in air, first segment: log a1 = 12.164, m1 = 3.
    # By hand: N = 10**(12.164 - 3 * 2) = 10**6.164 = 1,458,814 cycles.
    rec = get_library_curve("DNV-RP-C203:D:air")
    row = next(r for r in summary_table() if r["curve_id"] == rec.curve_id)
    assert row["unconfirmed"] is None
    assert rec.cycles(100.0) == pytest.approx(1_458_814, rel=1e-5)
    curve = SNCurve(**rec.model_dump())
    assert calculate_endurance(curve, 100.0) == pytest.approx(1_458_814, rel=1e-5)
