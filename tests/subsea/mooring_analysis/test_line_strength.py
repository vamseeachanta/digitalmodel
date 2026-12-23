"""Hand checks of IMO MSC.1/Circ.1175/Rev.2, appendix A, section 3."""

import pytest

from digitalmodel.subsea.mooring_analysis.line_strength import (
    adjusted_mbl,
    head_stern_breast_lines,
    ship_design_mbl,
)


def test_breaking_load_from_side_area():
    # 0.1 x 3,000 + 350 = 650 kN.
    assert ship_design_mbl(3000) == pytest.approx(650)


@pytest.mark.parametrize("bulk, lines", [(True, 6.49), (False, 8.49)])
def test_number_of_lines(bulk, lines):
    # 8.3e-4 x 3,000 = 2.49, plus 4 or 6.
    assert head_stern_breast_lines(3000, bulk_or_tanker=bulk) == pytest.approx(lines)


def test_other_numbers_of_lines():
    # Fewer lines: 650 x 8 / 6. More lines: 1.2 x 650 x 8 / 12, never above 650.
    assert adjusted_mbl(650, 8, 6) == pytest.approx(866.6667)
    assert adjusted_mbl(650, 8, 12) == pytest.approx(520)
    assert adjusted_mbl(650, 8, 9) == pytest.approx(650)


@pytest.mark.parametrize("area", [0, -1, float("nan"), float("inf"), True])
def test_bad_area_is_refused(area):
    with pytest.raises(ValueError, match="side_area_m2"):
        ship_design_mbl(area)
