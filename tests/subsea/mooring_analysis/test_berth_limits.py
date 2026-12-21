"""Berth line limit checks, with the arithmetic done by hand."""

import math

import pytest

from digitalmodel.subsea.mooring_analysis.berth_limits import Limit, Limits, check_lines, table
from digitalmodel.subsea.mooring_analysis.berth_pretension import BerthLine


def line(name="L", rise=0.0, mbl=700.0):
    # Horizontal run 10 m; ``rise`` metres down from the fairlead gives tan(angle) = rise / 10.
    return BerthLine(name, (0, 0, rise), (10, 0, 0), mbl)


FULL = Limits(
    line_fraction_of_mbl=Limit(0.5, "project basis, synthetic"),
    brake_fraction_of_ship_mbl=Limit(0.6, "project basis"),
    ship_design_mbl_kn=Limit(650.0, "0.1 x 3000 + 350 (IMO MSC.1/Circ.1175/Rev.2, 3.2.1)"),
    vertical_angle_deg=Limit(25.0, "project basis"),
)


def test_line_exactly_at_the_line_limit():
    # 0.5 x 700 = 350 kN: tension 350 gives utilisation 1.0. Brake holds 0.6 x 650 = 390 kN, so 350 / 390.
    (c,) = check_lines([line()], {"L": 350.0}, FULL)
    assert c.line_utilisation == pytest.approx(1.0)
    assert c.brake_utilisation == pytest.approx(350 / 390)
    assert c.brake_to_line_ratio == pytest.approx(390 / 700)
    assert c.governing == "line" and c.passes
    (c,) = check_lines([line()], {"L": 350.5}, FULL)
    assert c.line_utilisation > 1 and not c.passes and c.status == "FAIL"


def test_line_exactly_at_the_brake_limit():
    # Tension 390 kN = brake holding load: brake utilisation 1.0; the line is at 390 / 350 = 1.114.
    limits = Limits(
        brake_fraction_of_ship_mbl=FULL.brake_fraction_of_ship_mbl, ship_design_mbl_kn=FULL.ship_design_mbl_kn
    )
    (c,) = check_lines([line()], {"L": 390.0}, limits)
    assert c.brake_utilisation == pytest.approx(1.0)
    assert c.line_utilisation is None
    assert c.governing == "brake"
    assert c.passes


def test_brake_must_render_before_the_line_parts():
    # A 350 kN MBL line with a 390 kN brake: the brake holds more than the line breaks, ratio 1.114.
    (c,) = check_lines([line(mbl=350.0)], {"L": 100.0}, FULL)
    assert c.brake_to_line_ratio == pytest.approx(390 / 350)
    assert c.governing == "brake renders before line parts" and not c.passes


def test_line_exactly_at_the_angle_limit():
    # tan(25 deg) = 0.466308: rise 4.66308 m over 10 m. Utilisation 1.0, cos 25 = 0.906308.
    rise = 10 * math.tan(math.radians(25))
    (c,) = check_lines([line(rise=rise)], {"L": 10.0}, FULL)
    assert c.vertical_angle_deg == pytest.approx(25.0)
    assert c.angle_utilisation == pytest.approx(1.0)
    assert c.horizontal_share == pytest.approx(0.906308, abs=1e-6)
    assert c.passes
    # A rising line (negative angle) is checked by its size: -30 deg over 25 deg limit is 1.2.
    up = BerthLine("U", (0, 0, 0), (10, 0, 10 * math.tan(math.radians(30))), 700)
    (c,) = check_lines([up], {"U": 10.0}, FULL)
    assert c.angle_utilisation == pytest.approx(30 / 25)
    assert c.governing == "vertical angle" and c.status == "FAIL"


def test_missing_limit_is_not_evaluated():
    (c,) = check_lines([line(rise=2.0)], {"L": 100.0}, Limits())
    assert c.line_utilisation is None and c.brake_utilisation is None and c.angle_utilisation is None
    assert c.passes is None and c.status == "not evaluated"
    # A brake fraction without the ship design MBL cannot be evaluated either.
    (c,) = check_lines([line()], {"L": 100.0}, Limits(brake_fraction_of_ship_mbl=Limit(0.6, "x")))
    assert c.brake_utilisation is None
    # The angle alone still works.
    (c,) = check_lines([line(rise=2.0)], {"L": 100.0}, Limits(vertical_angle_deg=Limit(25, "x")))
    assert c.angle_utilisation == pytest.approx(math.degrees(math.atan(0.2)) / 25)


def test_table_and_inputs():
    text = table(check_lines([line("A"), line("B", rise=2.0)], {"A": 100.0, "B": 200.0}, Limits(vertical_angle_deg=Limit(25, "x"))))
    assert text.count("\n") == 3 and "not evaluated" in text
    with pytest.raises(ValueError, match="source"):
        Limit(25.0, " ")
    with pytest.raises(ValueError, match="positive"):
        Limit(0.0, "x")
    with pytest.raises(ValueError, match="no tension"):
        check_lines([line()], {}, FULL)
