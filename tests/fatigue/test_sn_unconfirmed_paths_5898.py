"""A caller who edits a public search result cannot lift a withdrawal (#5898 review).

The withdrawal of an id is held in a separate read-only mapping built at load
time, so clearing ``unconfirmed`` or renaming ``curve_id`` on a returned
record does not make a fresh lookup, or an earlier export, return a life.
Since r3, ``search_curves()``, ``get_catalog()`` and ``get_library_curve()``
return copies, so the edit does not reach another caller's search either.
"""

import pytest

from digitalmodel.fatigue import sn_library
from digitalmodel.fatigue.sn_library import (
    UnconfirmedSNCurveError,
    get_catalog,
    get_library_curve,
    search_curves,
    summary_table,
)
from digitalmodel.fatigue.sn_library_api import SNCurve, calculate_endurance

from .test_sn_unconfirmed_paths_5886 import WITHDRAWN


@pytest.fixture
def stored_row(request):
    """A search result for *curve_id*; restored after the test in case a
    regression hands out the library's own record again."""
    cid = request.param
    row = next(r for r in search_curves() if r.curve_id == cid)
    saved = row.model_dump()
    yield cid, row
    for key, value in saved.items():
        setattr(row, key, value)


@pytest.mark.parametrize("stored_row", WITHDRAWN, indirect=True)
def test_clearing_a_search_result_keeps_the_id_withdrawn(stored_row):
    cid, row = stored_row
    exported = SNCurve(**row.model_dump(exclude={"unconfirmed"}))
    row.unconfirmed = None
    # Without the fix both calls return a life, e.g. Ferritic-110 at 100 MPa:
    # 10**(13.60 - 3.5 * 2) = 10**6.60 = 3,981,071.7 cycles.
    with pytest.raises(UnconfirmedSNCurveError, match="withdrawn library curve"):
        get_library_curve(cid).cycles(100.0)
    with pytest.raises(UnconfirmedSNCurveError, match="withdrawn library curve"):
        calculate_endurance(exported, 100.0)
    with pytest.raises(UnconfirmedSNCurveError):
        get_library_curve(cid)


@pytest.mark.parametrize("stored_row", WITHDRAWN, indirect=True)
def test_renaming_a_search_result_keeps_the_lookup_withdrawn(stored_row):
    cid, row = stored_row
    row.unconfirmed = None
    row.curve_id = "USER:renamed:air"
    with pytest.raises(UnconfirmedSNCurveError, match="withdrawn library curve"):
        get_library_curve(cid)


def test_withdrawn_mapping_is_read_only_and_complete():
    sn_library._ensure_loaded()
    withdrawn = sn_library._WITHDRAWN
    assert sorted(withdrawn) == WITHDRAWN
    with pytest.raises(TypeError):
        withdrawn["DNV-RP-C203:D:air"] = "x"  # type: ignore[index]
    with pytest.raises(TypeError):
        del withdrawn[WITHDRAWN[0]]  # type: ignore[attr-defined]


@pytest.fixture
def fresh_library():
    """Rebuild the cache before and after, so a regression that hands out the
    cached records cannot leak one test's edits into the next."""
    sn_library._CURVE_LIST = sn_library._CURVE_DICT = None
    yield
    sn_library._CURVE_LIST = sn_library._CURVE_DICT = None


def _key(row):
    return dict(
        standard=row.standard,
        curve_class=row.curve_class,
        environment=row.environment,
    )


@pytest.mark.parametrize("cid", WITHDRAWN)
def test_editing_a_search_result_leaves_a_fresh_search_withdrawn(cid, fresh_library):
    """#5898 r3: a second caller reading by classification still refuses."""
    row = next(r for r in search_curves() if r.curve_id == cid)
    key = _key(row)
    row.unconfirmed = None
    row.curve_id = "USER:renamed:air"
    # Without the fix the shared record comes back edited and returns a life,
    # e.g. Ferritic-110 at 100 MPa: 10**(13.60 - 3.5 * 2) = 3,981,071.7 cycles.
    (fresh,) = search_curves(**key)
    assert fresh.curve_id == cid
    with pytest.raises(UnconfirmedSNCurveError):
        fresh.cycles(100.0)
    (other,) = get_catalog().filter(**key)
    assert other.curve_id == cid
    with pytest.raises(UnconfirmedSNCurveError):
        calculate_endurance(SNCurve(**other.model_dump()), 100.0)
    (summary,) = [
        s for s in summary_table() if all(s[k] == v for k, v in key.items())
    ]
    assert summary["curve_id"] == cid
    assert summary["unconfirmed"] == sn_library._WITHDRAWN[cid]


@pytest.mark.parametrize("cid", WITHDRAWN)
def test_editing_a_catalogue_row_leaves_a_fresh_search_withdrawn(cid, fresh_library):
    (row,) = [r for r in get_catalog().curves if r.curve_id == cid]
    key = _key(row)
    row.unconfirmed = None
    row.curve_id = "USER:renamed:air"
    (fresh,) = search_curves(**key)
    assert fresh.curve_id == cid
    with pytest.raises(UnconfirmedSNCurveError):
        fresh.cycles(100.0)


def test_editing_a_confirmed_lookup_leaves_the_library_unchanged(fresh_library):
    """A caller's own copy runs under its own id; the library row is untouched."""
    cid = "DNV-RP-C203:D:air"
    mine = get_library_curve(cid)
    mine.curve_id = "USER:my-D:air"
    mine.log_a1 = 13.0
    # DNV D in air at 100 MPa: 10**(12.164 - 3 * 2) = 10**6.164 = 1,458,814.26.
    assert get_library_curve(cid).cycles(100.0) == pytest.approx(1_458_814.26, rel=1e-8)
    # The edited copy: 10**(13.0 - 6) = 10,000,000 cycles.
    assert mine.cycles(100.0) == pytest.approx(1e7, rel=1e-12)
