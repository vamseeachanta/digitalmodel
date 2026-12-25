"""Fetkovich citation agrees with the literature survey (issue #2010).

Source checked: Fetkovich (1973), SPE 4529, doi:10.2118/4529-MS, deposited
abstract. About 40 oil-well back-pressure tests gave n from 0.568 to 1.000,
and the rate-pressure form is the gas-well back-pressure form. The survey
(docs/domains/production/production-engineering-literature.md, section 2)
records the same range; the class docstring must not drift from it.
"""

from digitalmodel.production_engineering.ipr_models import FetkovichIpr

DOC = FetkovichIpr.__doc__ or ""


def test_docstring_states_observed_exponent_range():
    assert "0.568" in DOC and "1.000" in DOC


def test_docstring_names_gas_well_back_pressure_form_and_doi():
    assert "back-pressure" in DOC
    assert "10.2118/4529-MS" in DOC


def test_theoretical_interval_is_not_presented_as_observed():
    assert "not an observed" in DOC
