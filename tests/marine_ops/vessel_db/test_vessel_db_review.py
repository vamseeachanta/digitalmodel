"""Code-review findings of the vessel_db module report (#7862)."""

from __future__ import annotations

import math

import pytest

from digitalmodel.marine_ops.vessel_db.gyradii import estimate_gyradii
from digitalmodel.marine_ops.vessel_db.loader import Record
from digitalmodel.marine_ops.vessel_db.mass_properties import from_record


def _rec(**fields):
    return Record(name="Synthetic barge", scope="floating", layer="particulars",
                  vessel_type=fields.pop("_type", "barge"), raw_fields=fields)


def test_loa_fallback_is_named_in_provenance():
    """F1: with no LBP the pitch and yaw radii come from LOA; the basis must say so."""
    mp = from_record(_rec(displacement_t=10000.0, beam_m=30.0, loa_m=120.0))
    assert mp.gyradii_m["kyy"] == pytest.approx(0.25 * 120.0)
    assert "loa" in mp.provenance["Iyy"]
    assert "loa" in mp.provenance["Izz"]
    assert "length_bp" not in mp.provenance["Iyy"]


def test_lbp_basis_unchanged_when_lbp_given():
    mp = from_record(_rec(displacement_t=10000.0, beam_m=30.0, lbp_m=110.0, loa_m=120.0))
    assert mp.provenance["Iyy"] == "estimated:kyy=0.25*length_bp"
    assert mp.gyradii_m["kyy"] == pytest.approx(27.5)


def test_body_block_with_missing_inertia_names_the_gap():
    """F2: a record with no beam has no Ixx; the OrcaWave block must refuse with the gap named."""
    mp = from_record(_rec(displacement_t=10000.0, lbp_m=110.0))
    assert "kxx" in mp.gaps
    with pytest.raises(ValueError, match="kxx"):
        mp.orcawave_body_block()


@pytest.mark.parametrize("bad", [math.inf, -math.inf, math.nan])
def test_non_finite_dimension_is_refused(bad):
    """F3: inf gave an infinite radius and NaN was dropped silently."""
    with pytest.raises(ValueError):
        estimate_gyradii(bad, 100.0)
    with pytest.raises(ValueError):
        estimate_gyradii(20.0, bad)


def test_missing_dimensions_still_omitted():
    assert estimate_gyradii(None, None) == {}
    assert set(estimate_gyradii(20.0, None)) == {"kxx_roll"}
    # Zero and negative values stay "not available" (pinned in test_gyradii.py).
    assert estimate_gyradii(-1.0, 0.0) == {}
