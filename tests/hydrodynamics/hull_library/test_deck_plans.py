"""Baseline geometry, analytic area and SVG contracts for deck arrangements."""

from xml.etree import ElementTree as ET

import numpy as np
import pytest

from digitalmodel.hydrodynamics.hull_library.parametric_form import (
    MonohullFormParameters,
    generate_profile,
)


@pytest.fixture
def api():
    from digitalmodel.hydrodynamics.hull_library import deck_plans

    return deck_plans


def test_box_outlines_and_bay_areas(api, box_profile):
    result = api.build_deck_plans(box_profile, [("Hold", 2), ("Main", 12)], [70, 12.5])
    assert [deck.name for deck in result.decks] == ["Main", "Hold"]
    np.testing.assert_array_equal(result.profile[0], result.profile[-1])
    np.testing.assert_allclose(result.bay_edges, [0, 12.5, 70, 100])
    for deck in result.decks:
        (outline,) = deck.outlines
        np.testing.assert_array_equal(outline[0], outline[-1])
        assert set(outline[:, 1]) == {-10, 10}
        assert deck.bay_areas == pytest.approx([250, 1150, 600], rel=0.005)
        assert sum(deck.bay_areas) == pytest.approx(2000, rel=0.005)


def test_parametric_wigley_waterline_and_clipping(api):
    profile = generate_profile(
        MonohullFormParameters(
            length_bp=100,
            beam=20,
            draft=8,
            depth=12,
            wigley=True,
            cb=4 / 9,
            bilge_radius_fraction=0,
        )
    )
    result = api.build_deck_plans(profile, [("Lower", 4), ("Main", 8)], [50])
    for deck, half_beam in zip(result.decks, [10, 7.5], strict=True):
        np.testing.assert_allclose(
            deck.bulkheads, [[[50, -half_beam], [50, half_beam]]]
        )
        (outline,) = deck.outlines
        np.testing.assert_array_equal(outline[0], outline[-1])
        assert np.max(np.abs(outline[outline[:, 0] == 0, 1])) == 0
        assert sum(deck.bay_areas) == pytest.approx(
            100 * 2 * half_beam * 2 / 3, rel=0.005
        )
    np.testing.assert_allclose(result.profile_bulkheads, [[[50, 0], [50, 12]]])


def test_deck_ends_at_keel_crossing(api, box_profile):
    box_profile.keel_profile = [(0, 0), (50, 0), (100, 10)]
    result = api.build_deck_plans(box_profile, [("Lower", 5)], [60, 80])
    (deck,) = result.decks
    (outline,) = deck.outlines
    assert max(outline[:, 0]) == 75
    np.testing.assert_allclose(deck.bulkheads, [[[60, -10], [60, 10]]])
    np.testing.assert_allclose(
        result.profile_bulkheads,
        [
            [[60, 2], [60, 12]],
            [[80, 6], [80, 12]],
        ],
    )
    np.testing.assert_allclose(deck.bay_areas, [1200, 300, 0])


def test_deck_above_depth(api, box_profile):
    with pytest.raises(ValueError, match="(?i)depth"):
        api.build_deck_plans(box_profile, [("Flying", 12.1)], [])


@pytest.mark.parametrize("bulkheads,spacing", [([101], 1), ([np.nan], 1), ([], 0)])
def test_invalid_layout(api, box_profile, bulkheads, spacing):
    with pytest.raises(ValueError):
        api.build_deck_plans(
            box_profile, [("Main", 10)], bulkheads, frame_spacing=spacing
        )


def test_svg_deck_order_bulkheads_and_frame_ruler(api, box_profile, tmp_path):
    result = api.build_deck_plans(
        box_profile, [("Hold", 3), ("A & B", 12)], [35], frame_spacing=25
    )
    np.testing.assert_allclose(result.frames, [0, 25, 50, 75, 100])
    path = api.export_deck_plans_svg(result, tmp_path / "plans.svg")
    root = ET.parse(path).getroot()
    ns = {"s": "http://www.w3.org/2000/svg"}
    groups = root.findall("s:g", ns)
    assert [g.get("class") for g in groups] == ["profile", "deck", "deck", "frames"]
    assert [
        "A & B" in groups[1].findtext("s:text", namespaces=ns),
        "Hold" in groups[2].findtext("s:text", namespaces=ns),
    ] == [True, True]
    for group in groups[:-1]:
        assert len(group.findall("s:line[@class='bulkhead']", ns)) == 1
    assert len(groups[-1].findall("s:line[@class='tick']", ns)) == 5


def test_keel_hump_splits_waterline(api, box_profile):
    box_profile.keel_profile = [(0, 0), (50, 10), (100, 0)]
    (deck,) = api.build_deck_plans(box_profile, [("Lower", 5)], [50]).decks
    aft, fore = deck.outlines
    assert max(aft[:, 0]) == 25
    assert min(fore[:, 0]) == 75
    assert len(deck.bulkheads) == 0
    np.testing.assert_allclose(deck.bay_areas, [500, 500])


def test_shared_sampler_keeps_reference_coordinates(api, ship_profile):
    from digitalmodel.hydrodynamics.hull_library.hull_surface_brep import (
        profile_point_grid,
    )
    from digitalmodel.hydrodynamics.hull_library.hull_surface_brep_sampling import (
        reference_section,
    )

    section = profile_point_grid(ship_profile, 9, 7)[3]
    np.testing.assert_allclose(
        reference_section(ship_profile, section[0, 0], section[:, 2]),
        section[:, 1],
        atol=1e-12,
    )


def test_decimal_frame_at_forward_end(api, box_profile):
    box_profile.stations[-1].x_position = 4.1
    box_profile.stations[1].x_position = 2
    plans = api.build_deck_plans(box_profile, [("Main", 10)], [], frame_spacing=0.1)
    assert plans.frames[-1] == pytest.approx(4.1)


def test_excessive_frame_count(api, box_profile):
    with pytest.raises(ValueError, match="frame"):
        api.build_deck_plans(box_profile, [("Main", 10)], [], frame_spacing=0.0009)


def test_xml_control_in_name(api, box_profile):
    with pytest.raises(ValueError, match="name"):
        api.build_deck_plans(box_profile, [("A\x00B", 10)], [])
