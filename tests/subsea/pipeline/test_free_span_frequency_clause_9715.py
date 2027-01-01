"""Clause cites of the free-span natural frequency, DNV-RP-F105 (February 2006) (#9715).

Sec. 6.7.2 holds the fundamental frequency formula with the static-deflection
term, Sec. 6.9.1 the added mass coefficient and Sec. 6.7.1 the L/Ds < 140 limit
of the approximate formulae. Sec. 6.8 covers higher order modes, so the
fundamental-mode docstrings must not cite it. Clause numbers are assumed: they
come from the issue and are not yet checked against the DNV copy.
"""
import re

from digitalmodel.subsea.pipeline.free_span import span_natural_frequency as snf
from digitalmodel.subsea.pipeline.free_span.span_natural_frequency import (
    SpanNaturalFrequency,
)

DOCS = {
    "module": snf.__doc__,
    "class": SpanNaturalFrequency.__doc__,
    "_fn": SpanNaturalFrequency._fn.__doc__,
    "fn_IL": SpanNaturalFrequency.fn_IL.__doc__,
    "fn_CF": SpanNaturalFrequency.fn_CF.__doc__,
}


def test_no_fundamental_frequency_doc_cites_sec_6_8():
    # The module doc may say what Sec. 6.8 is, once, to explain why it is not used.
    note = "Sec. 6.8 covers higher order modes"
    assert snf.__doc__.count(note) == 1
    for name, doc in DOCS.items():
        assert not re.search(r"6\.8", doc.replace(note, "")), name


def test_each_frequency_doc_cites_sec_6_7_2():
    for name, doc in DOCS.items():
        assert "6.7.2" in doc, name


def test_module_doc_cites_added_mass_clause_and_ld_limit():
    doc = snf.__doc__
    assert "6.9.1" in doc
    assert "6.7.1" in doc and "140" in doc
