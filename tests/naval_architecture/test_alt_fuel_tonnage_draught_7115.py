"""F3 of the #7115 report: the shared ITC 69 tonnage equations refuse a moulded
draught above the moulded depth, as the naval_architecture facade does.

Synthetic inputs only. Regulation 4 caps (4d/3D)^2 at unity, which covers
0.75 D < d <= D; a draught above the depth puts the deck below the waterline
and is outside concept screening.

Hand case at the boundary: V = 100 000 m3, Vc = 60 000 m3, d = D = 12 m gives
4d/3D = 4/3, so the factor is capped at 1; K2 = 0.2 + 0.02 log10(60 000)
= 0.295563025 and the cargo term is K2 x Vc = 17 733.7815.
"""

from importlib import import_module

import pytest

eq = import_module("digitalmodel.alt_fuel_ship_sizing.tonnage")
facade = import_module("digitalmodel.naval_architecture.tonnage")


@pytest.mark.parametrize("draught, depth", [(12.000001, 12.0), (15.0, 10.0), (1e300, 1.0)])
def test_draught_above_depth_refused_by_both_entry_points(draught, depth):
    with pytest.raises(ValueError, match="moulded_draught_m cannot exceed moulded_depth_m"):
        eq.tonnage(100_000.0, 60_000.0, draught, depth)
    with pytest.raises(ValueError, match="moulded_draught_m cannot exceed moulded_depth_m"):
        facade.tonnage(100_000.0, 60_000.0, draught, depth)


def test_draught_equal_to_depth_still_capped_at_unity():
    result = eq.tonnage(100_000.0, 60_000.0, 12.0, 12.0)
    assert result.draught_depth_factor == 1.0
    assert result.k2 == pytest.approx(0.2955630250, rel=1e-9)
    assert result.cargo_term == pytest.approx(17_733.7815, rel=1e-8)
    assert facade.tonnage(100_000.0, 60_000.0, 12.0, 12.0) == result
