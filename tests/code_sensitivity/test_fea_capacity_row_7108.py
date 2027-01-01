"""Review of the ``fea_capacity`` adapter (#7108): what a CapacityRow may carry.

The module rule: a value requires evidence, a verdict requires a value, and a
row without a value names the missing evidence. The report prints a verdict as
PASS only for ``True`` and FAIL only for ``False`` (``report._verdict``), and it
marks the prepared FE deck as solved only when a row's ``deck_sha256`` equals
the lowercase hex digest of the deck (``FeaPreparation.sha256``).
"""

from __future__ import annotations

import numpy as np
import pytest

from digitalmodel.code_sensitivity.fea_capacity import FEA, CapacityRow
from digitalmodel.code_sensitivity.report import _verdict

BASE = dict(kind=FEA, basis="b", method="m", acceptance="a", tool="t")
SOLVED = dict(BASE, value=0.7, evidence="run 7, mesh 2.5 mm")


@pytest.mark.parametrize("verdict", [1, 0, "PASS", np.bool_(True)])
def test_verdict_must_be_a_bool(verdict):
    # Before the fix, 1 was kept, and the report printed "verdict not established"
    # in a cell coloured as PASS (the colour map treats 1 as True).
    assert _verdict(verdict) == "verdict not established"
    with pytest.raises(ValueError, match="verdict must be True, False or None"):
        CapacityRow(**SOLVED, verdict=verdict)


def test_bool_verdicts_are_kept():
    assert CapacityRow(**SOLVED, verdict=True).verdict is True
    assert CapacityRow(**SOLVED, verdict=False).verdict is False
    assert CapacityRow(**SOLVED).verdict is None


@pytest.mark.parametrize("field", ["basis", "method", "acceptance", "tool"])
def test_blank_required_text_is_refused(field):
    with pytest.raises(ValueError, match="required"):
        CapacityRow(**{**BASE, field: "   "}, status="no solved FE model")


def test_blank_evidence_is_not_evidence():
    with pytest.raises(ValueError, match="evidence"):
        CapacityRow(**BASE, value=0.7, evidence=" \t")


def test_blank_status_does_not_name_missing_evidence():
    with pytest.raises(ValueError, match="missing evidence"):
        CapacityRow(**BASE, status="  ")


@pytest.mark.parametrize("digest", ["abc", "A" * 64, "g" * 64, 123])
def test_deck_sha256_is_a_lowercase_hex_digest(digest):
    with pytest.raises(ValueError, match="deck_sha256"):
        CapacityRow(**SOLVED, deck_sha256=digest)


def test_deck_sha256_requires_a_value():
    with pytest.raises(ValueError, match="deck_sha256"):
        CapacityRow(**BASE, status="no solved FE model", deck_sha256="0" * 64)


def test_valid_deck_sha256_is_kept():
    assert CapacityRow(**SOLVED, deck_sha256="0f" * 32).deck_sha256 == "0f" * 32
