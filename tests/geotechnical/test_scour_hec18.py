"""FHWA-HIF-12-003 (2012), section 7.2 and Example Problem 1."""

import math
from dataclasses import replace

import numpy as np
import pytest

from digitalmodel.citations.schema import CitationResolutionError
from digitalmodel.geotechnical import scour


def screen(**changes):
    inputs = dict(
        pile_diameter_m=1.0,
        current_velocity_ms=0.5,
        water_depth_m=2.0,
        bed_condition="clear_water",
    )
    return scour.monopile_scour_depth_hec18(**(inputs | changes))


def test_example_1_equation_and_cap_to_printed_precision():
    # Section 7.10.1, pp. 7.27-7.28. Aligned round nose and circular
    # cylinder have identical K1 and K2. Convert the printed US inputs once.
    ft = 0.3048
    result = screen(
        pile_diameter_m=4.0 * ft,
        water_depth_m=10.2 * ft,
        current_velocity_ms=11.02 * ft,
        bed_condition="plane_bed",
    )
    assert round(result.froude_number, 2) == 0.61
    assert round(result.uncapped_scour_depth_m / (10.2 * ft), 2) == 0.97
    assert round(result.uncapped_scour_depth_m / ft, 1) == 9.9
    assert round(result.scour_depth_m / ft, 1) == 9.6
    assert result.scour_to_diameter_ratio == 2.4
    assert result.status == "SCREENING"
    (citation,) = result.citations
    assert citation.code_id == "FHWA-HIF-12-003"


@pytest.mark.parametrize(("fr", "cap"), [(0.799999, 2.4), (0.8, 2.4), (0.800001, 3.0)])
def test_equation_7_2_transition(fr, cap):
    # sqrt(g*y1) = 10 m/s and y1/a is large enough for both caps to bind.
    result = screen(water_depth_m=100.0 / 9.81, current_velocity_ms=10 * fr)
    assert result.uncapped_scour_depth_m > 3.0
    assert result.scour_to_diameter_ratio == cap


@pytest.mark.parametrize(
    ("speed", "cap"),
    [
        (math.nextafter(8.502, -math.inf), 2.4),
        (8.502, 2.4),
        (math.nextafter(8.502, math.inf), 3.0),
    ],
)
def test_equation_7_2_transition_with_rounded_froude(speed, cap):
    # Eq. 7.2: 8.502 / sqrt(9.81 * 11.513125) = 0.8 in decimal arithmetic.
    result = screen(water_depth_m=11.513125, current_velocity_ms=speed)
    assert result.uncapped_scour_depth_m > 3.0
    assert result.scour_depth_m == cap


@pytest.mark.parametrize(
    ("bed", "medium", "expected_k3"),
    [
        ("clear_water", None, 1.1),
        ("plane_bed", None, 1.1),
        ("antidune", None, 1.1),
        ("small_dunes", None, 1.1),
        ("medium_dunes", 1.1, 1.1),
        ("medium_dunes", 1.15, 1.15),
        ("medium_dunes", 1.2, 1.2),
        ("large_dunes", None, 1.3),
    ],
)
def test_uncapped_bed_factors(bed, medium, expected_k3):
    # At a=y1=1 m, Eq. 7.1 reduces to ys=2*K3*Fr**0.43 metres.
    result = screen(
        water_depth_m=1.0,
        current_velocity_ms=0.25 * math.sqrt(9.81),
        bed_condition=bed,
        medium_dune_k3=medium,
    )
    assert result.k3 == expected_k3
    assert result.scour_depth_m == pytest.approx(2 * expected_k3 * 0.25**0.43)
    assert result.uncapped_scour_depth_m == result.scour_depth_m


@pytest.mark.parametrize(
    "changes",
    [
        {"bed_condition": "live_bed"},
        {"bed_condition": np.array(["medium_dunes"]), "medium_dune_k3": 1.15},
        {"bed_condition": "medium_dunes", "medium_dune_k3": np.array([1.15])},
        {"bed_condition": "medium_dunes"},
        {"bed_condition": "medium_dunes", "medium_dune_k3": 1.09},
        {"bed_condition": "medium_dunes", "medium_dune_k3": 1.21},
        {"bed_condition": "medium_dunes", "medium_dune_k3": math.nan},
        {"medium_dune_k3": 1.3},
        {"water_depth_m": 0},
        {"water_depth_m": math.nan},
        {"pile_diameter_m": -1},
        {"pile_diameter_m": math.inf},
        {"current_velocity_ms": -0.1},
        {"current_velocity_ms": math.nan},
        {"pile_diameter_m": True},
        {"water_depth_m": "2 ft"},
    ],
)
def test_rejects_invalid_inputs(changes):
    with pytest.raises((ValueError, TypeError)):
        screen(**changes)


def test_zero_current():
    result = screen(current_velocity_ms=0.0)
    assert result.status == "NO_FLOW"
    assert result.scour_depth_m == result.scour_to_diameter_ratio == 0


def test_wide_pier_screening_boundary():
    with pytest.raises(ValueError, match="7.4"):
        screen(water_depth_m=0.79)
    assert screen(water_depth_m=0.8).status == "SCREENING"


@pytest.mark.parametrize(
    "depth", [math.nextafter(1.2, -math.inf), 1.2, math.nextafter(1.2, math.inf)]
)
def test_wide_pier_boundary_with_rounded_depth_ratio(depth):
    inputs = dict(pile_diameter_m=1.5, water_depth_m=depth, current_velocity_ms=1.0)
    # Section 7.4 requires y1/a strictly below 0.8, not equal to it.
    if depth < 1.2:
        with pytest.raises(ValueError, match="7.4"):
            screen(**inputs)
    else:
        assert screen(**inputs).status == "SCREENING"


@pytest.mark.parametrize(
    "changes",
    [
        {"water_depth_m": 1e308},  # g*y1 overflows in the Froude number.
        {"water_depth_m": 1e100, "pile_diameter_m": 1e-300},  # y1/a overflows.
        {"current_velocity_ms": 5e-324},  # Nonzero speed underflows to Fr=0.
    ],
)
def test_unrepresentable_intermediates_raise(changes):
    with pytest.raises(ValueError):
        screen(**changes)


def test_similar_flow_scales_depth_but_preserves_ratio():
    result = screen()
    # Independent Eq. 7.1 evaluation: 2*1.1*1**0.65*2**0.35
    # * (0.5/sqrt(9.81*2))**0.43 gives 1.0975 m to four decimals.
    assert result.scour_depth_m == pytest.approx(1.0975, abs=0.00005)
    scaled = screen(pile_diameter_m=4.0, water_depth_m=8.0, current_velocity_ms=1.0)
    assert scaled.scour_depth_m == pytest.approx(4 * result.scour_depth_m)
    assert scaled.scour_to_diameter_ratio == pytest.approx(
        result.scour_to_diameter_ratio
    )


def test_source_revision_mismatch_fails_at_calculation(monkeypatch):
    monkeypatch.setattr(
        scour, "HEC18_CITATION", replace(scour.HEC18_CITATION, revision="other")
    )
    with pytest.raises(CitationResolutionError, match="FHWA-HIF-12-003"):
        screen()
