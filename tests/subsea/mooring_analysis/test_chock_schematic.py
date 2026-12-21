"""Chock and fairlead schematic: angle rule and a well-formed drawing."""
import math
import xml.etree.ElementTree as ET

import pytest

from digitalmodel.subsea.mooring_analysis.chock_schematic import (
    LOAD_LINE_MIN_BULWARK_M, LeadGeometry, chock_schematic_svg, vertical_angle_deg)


def test_default_example_angle_by_hand():
    # chock 8.0 + 0.7 = 8.7 m above water; shore fitting 2.0 m; drop 6.7 m over 18.0 m
    g = LeadGeometry(8.0, 0.7, 2.0, 18.0)
    assert g.lead_above_water_m == pytest.approx(8.7)
    assert g.drop_m == pytest.approx(6.7)
    assert g.vertical_angle_deg == pytest.approx(math.degrees(math.atan(6.7 / 18.0)))
    assert g.vertical_angle_deg == pytest.approx(20.4164, abs=1e-4)


def test_hull_run_is_added_to_the_plan_length():
    # 6.7 m drop over 18.0 m plan plus 4.0 m on the hull: atan(6.7 / 22.0) = 16.938 deg
    assert vertical_angle_deg(6.7, 18.0, 4.0) == pytest.approx(16.9379, abs=1e-4)
    assert LeadGeometry(8.0, 0.7, 2.0, 18.0, 4.0).vertical_angle_deg == pytest.approx(16.9379, abs=1e-4)


def test_rejects_impossible_geometry():
    with pytest.raises(ValueError):
        LeadGeometry(8.0, 0.7, 2.0, 0.0)
    with pytest.raises(ValueError):
        LeadGeometry(0.0, 0.7, 2.0, 18.0)
    with pytest.raises(ValueError):
        vertical_angle_deg(1.0, 0.0)


def test_svg_is_well_formed_and_labels_both_fittings():
    svg = chock_schematic_svg()
    root = ET.fromstring(svg)
    assert root.tag.endswith("svg")
    text = " ".join(t.text or "" for t in root.iter() if t.tag.endswith("text"))
    for word in ("closed chock", "roller fairlead", "bitt", "shore fitting", "20.4°", "angle measured at the dot"):
        assert word in text
    assert LOAD_LINE_MIN_BULWARK_M == 1.0


def test_project_values_are_labelled():
    svg = chock_schematic_svg(LeadGeometry(12.5, 0.7, 4.6, 30.0), LeadGeometry(12.5, 0.4, 4.6, 30.0))
    assert "freeboard 12.5 m" in svg and "plan length 30.0 m" in svg
