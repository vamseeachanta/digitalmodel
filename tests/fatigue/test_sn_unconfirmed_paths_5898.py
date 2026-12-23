"""A caller who edits a public search result cannot lift a withdrawal (#5898 review).

``search_curves()`` and ``get_catalog()`` hand out the library's own records.
The withdrawal of an id is held in a separate read-only mapping built at load
time, so clearing ``unconfirmed`` or renaming ``curve_id`` on a returned
record does not make a fresh lookup, or an earlier export, return a life.
"""

import pytest

from digitalmodel.fatigue import sn_library
from digitalmodel.fatigue.sn_library import (
    UnconfirmedSNCurveError,
    get_library_curve,
    search_curves,
)
from digitalmodel.fatigue.sn_library_api import SNCurve, calculate_endurance

from .test_sn_unconfirmed_paths_5886 import WITHDRAWN


@pytest.fixture
def stored_row(request):
    """The library's own record for *curve_id*, restored after the test."""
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
