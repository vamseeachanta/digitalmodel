"""Edition attributes and citation sidecar of API_TR_5C3 (#4638)."""

import datetime

import pytest

from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.structural.pipe_capacity import api_tr_5c3

from .test_collapse_regimes_4634 import MODULES, _api


@pytest.mark.parametrize("module_name", MODULES)
def test_attributes_name_the_2008_first_edition(module_name):
    api = _api(module_name)
    assert api.edition == "first"
    assert api.release_date == datetime.date(2008, 12, 1)
    assert api_tr_5c3.COLLAPSE_CITATION.revision == str(api.release_date.year)


@pytest.mark.parametrize("module_name", MODULES)
def test_cited_pressure_matches_the_plain_float(module_name):
    # D/t 10 at 80 ksi: 14,400 psi, the hand value of test_collapse_regimes_4634.
    api = _api(module_name)
    cited = api.get_collapse_pressure_cited()
    assert isinstance(api.get_collapse_pressure(), float)
    assert cited.value == api.get_collapse_pressure() == pytest.approx(14_400.0, abs=0.006)
    assert cited.units == "psi"
    assert cited.citation == api_tr_5c3.COLLAPSE_CITATION
    assert api.get_collapse_pressure_cited(0.5).value == api.get_collapse_pressure(0.5)


@pytest.mark.parametrize("module_name", MODULES)
@pytest.mark.parametrize("pressure", [None, 3_000.0])
def test_cited_wall_matches_the_plain_float(module_name, pressure):
    api = _api(module_name, p_o=2_000.0)
    cited = api.get_collapse_minimum_thickness_cited(pressure)
    assert cited.value == api.get_collapse_minimum_thickness(pressure)
    assert cited.units == "in"
    assert cited.citation.code_id == "API-TR-5C3"
    assert "numerical inverse" in cited.citation.note


def test_missing_page_fails_closed(monkeypatch, tmp_path):
    monkeypatch.setattr(api_tr_5c3, "_BASIS", tmp_path)
    with pytest.raises(CitationResolutionError, match="page_missing"):
        _api(MODULES[0]).get_collapse_pressure_cited()
