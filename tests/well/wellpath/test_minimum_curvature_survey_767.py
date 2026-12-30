"""Public minimum-curvature survey for the Deckhand tool ``well_path``.

aceengineer-website issue #767. Checks:

* published worked example: USGS Water-Resources Investigations Report
  83-4275 (Kierstein, 1984), "Example 2 Multiple-survey stations", p. 21.
  The report is a US Government work in the public domain. Depths in feet;
  azimuth and inclination in degrees and minutes; results printed to 0.01 ft.
  The 400 ft row prints latitude before departure (35.38, 97.35); the other
  rows print departure before latitude.
* closed forms: a constant-build arc in a vertical plane and a constant-radius
  azimuth turn at 90 degrees inclination;
* a dogleg of zero and one of 1e-9 degrees (ratio factor -> 1);
* refusals: depth that does not increase, inclination outside 0 to 180 degrees
  and a dogleg of 180 degrees between two stations.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.well.wellpath.workflow import minimum_curvature_survey, router


def _dm(degrees: int, minutes: int) -> float:
    return degrees + minutes / 60.0


def _station(md: float, inc: float, azi: float) -> dict[str, float]:
    return {"measured_depth_m": md, "inclination_deg": inc, "azimuth_deg": azi}


USGS_EXAMPLE_2 = [
    # depth ft, azimuth (deg, min), inclination (deg, min), TVD, departure (E), latitude (N)
    (0.0, (72, 8), (14, 30), 0.0, 0.0, 0.0),
    (100.0, (69, 7), (14, 40), 96.78, 23.74, 8.36),
    (200.0, (70, 5), (15, 0), 193.45, 47.74, 17.27),
    (300.0, (69, 21), (15, 20), 289.96, 72.28, 26.34),
    (400.0, (71, 1), (15, 35), 386.34, 97.35, 35.38),
]


def test_usgs_wri_83_4275_example_2_matches_printed_table():
    stations = [
        _station(md, _dm(*inc), _dm(*azi)) for md, azi, inc, *_ in USGS_EXAMPLE_2
    ]
    result = minimum_curvature_survey(stations, dls_course_length=100.0)
    for row, (_, _, _, tvd, east, north) in zip(result["stations"], USGS_EXAMPLE_2):
        assert row["tvd"] == pytest.approx(tvd, abs=0.01)
        assert row["east"] == pytest.approx(east, abs=0.01)
        assert row["north"] == pytest.approx(north, abs=0.01)
    assert result["total_tvd"] == pytest.approx(386.34, abs=0.01)
    assert result["horizontal_displacement"] == pytest.approx(
        math.hypot(97.35, 35.38), abs=0.02
    )
    assert result["method"].startswith("minimum curvature")


def test_constant_build_arc_matches_closed_form():
    # Build from vertical to 60 deg over 600 m at constant rate, azimuth 45 deg.
    length, final_inc = 600.0, 60.0
    n = 7
    stations = [
        _station(length * k / (n - 1), final_inc * k / (n - 1), 45.0) for k in range(n)
    ]
    result = minimum_curvature_survey(stations, vertical_section_azimuth_deg=45.0)
    radius = length / math.radians(final_inc)
    last = result["stations"][-1]
    assert last["tvd"] == pytest.approx(
        radius * math.sin(math.radians(final_inc)), rel=1e-12
    )
    horizontal = radius * (1.0 - math.cos(math.radians(final_inc)))
    assert last["vertical_section"] == pytest.approx(horizontal, rel=1e-12)
    assert last["north"] == pytest.approx(horizontal / math.sqrt(2.0), rel=1e-12)
    assert last["east"] == pytest.approx(horizontal / math.sqrt(2.0), rel=1e-12)
    # 10 deg per 100 m is 3 deg per 30 m at every station after the first.
    assert all(
        r["dls"] == pytest.approx(3.0, rel=1e-12) for r in result["stations"][1:]
    )
    assert result["max_dls"] == pytest.approx(3.0, rel=1e-12)


def test_horizontal_azimuth_turn_matches_closed_form():
    # 90 deg turn at 90 deg inclination over 300 m from north to east.
    length, turn = 300.0, 90.0
    stations = [_station(1000.0 + length * k / 3, 90.0, turn * k / 3) for k in range(4)]
    tie_in = {"tvd": 950.0, "north": 10.0, "east": -5.0}
    result = minimum_curvature_survey(stations, tie_in=tie_in)
    radius = length / math.radians(turn)
    last = result["stations"][-1]
    assert last["tvd"] == pytest.approx(950.0, abs=1e-9)
    assert last["north"] == pytest.approx(10.0 + radius, rel=1e-12)
    assert last["east"] == pytest.approx(-5.0 + radius, rel=1e-12)
    first = result["stations"][0]
    assert (first["tvd"], first["north"], first["east"]) == (950.0, 10.0, -5.0)


@pytest.mark.parametrize("delta_deg", [0.0, 1.0e-9])
def test_zero_and_near_zero_dogleg_is_a_straight_line(delta_deg):
    stations = [_station(0.0, 30.0, 120.0), _station(100.0, 30.0 + delta_deg, 120.0)]
    # 1e-9 deg of build moves TVD by about 4e-10 m, inside rel=1e-9.
    last = minimum_curvature_survey(stations)["stations"][-1]
    assert last["tvd"] == pytest.approx(100.0 * math.cos(math.radians(30.0)), rel=1e-9)
    horizontal = 100.0 * math.sin(math.radians(30.0))
    assert last["north"] == pytest.approx(
        horizontal * math.cos(math.radians(120.0)), rel=1e-9
    )
    assert last["east"] == pytest.approx(
        horizontal * math.sin(math.radians(120.0)), rel=1e-9
    )
    assert last["dls"] == pytest.approx(0.0, abs=1e-6)


@pytest.mark.parametrize(
    ("stations", "message"),
    [
        ([_station(0.0, 0.0, 0.0), _station(0.0, 1.0, 0.0)], "increasing"),
        ([_station(100.0, 0.0, 0.0), _station(50.0, 1.0, 0.0)], "increasing"),
        ([_station(0.0, -1.0, 0.0), _station(10.0, 1.0, 0.0)], "between 0 and 180"),
        ([_station(0.0, 0.0, 0.0), _station(10.0, 181.0, 0.0)], "between 0 and 180"),
        ([_station(0.0, 90.0, 0.0), _station(10.0, 90.0, 180.0)], "180 degrees"),
        ([_station(0.0, 0.0, 0.0)], "at least two"),
    ],
)
def test_refusals(stations, message):
    with pytest.raises(ValueError, match=message):
        minimum_curvature_survey(stations)


@pytest.mark.parametrize(
    ("first", "second"),
    [
        ((10.0, 0.0), (170.0, 180.0)),
        ((37.0, 23.0), (143.0, 203.0)),
        ((90.0, 0.0), (90.0, 180.0)),
    ],
)
def test_antiparallel_stations_are_refused_despite_rounding(first, second):
    # Opposite tangents: acos of the rounded cosine can sit ~1.5e-8 rad below pi.
    stations = [_station(0.0, *first), _station(100.0, *second)]
    with pytest.raises(ValueError, match="180 degrees"):
        minimum_curvature_survey(stations)


def test_near_antiparallel_accepted_pair_follows_the_semicircle():
    # 90 deg inclination, azimuth 0 to 179.9999999 deg over 100 m: a horizontal
    # half circle of radius 100 / pi, so east -> 2 R and TVD stays 0 (cos 90 deg
    # rounds to 6e-17, which the ratio factor of about 7e8 lifts to about 5e-6 m).
    stations = [_station(0.0, 90.0, 0.0), _station(100.0, 90.0, 179.9999999)]
    last = minimum_curvature_survey(stations)["stations"][-1]
    assert last["east"] == pytest.approx(200.0 / math.pi, rel=1e-6)
    assert last["tvd"] == pytest.approx(0.0, abs=1e-5)


@pytest.mark.parametrize("key", ["tvd", "north", "east"])
def test_tie_in_defaults_only_omitted_coordinates(key):
    stations = [_station(1000, 0, 0), _station(1030, 0, 0)]
    last = minimum_curvature_survey(stations, tie_in={"tvd": 950})["stations"][-1]
    assert (last["tvd"], last["north"], last["east"]) == (980, 0, 0)
    with pytest.raises(ValueError, match=f"tie_in[.]{key}"):
        minimum_curvature_survey(stations, tie_in={key: None})


def test_router_rejects_antiparallel_stations_before_writing(tmp_path):
    stations = [_station(0, 87, 5), _station(100, 93, 185)]
    with pytest.raises(ValueError, match="180 degrees"):
        router({"wellpath": {"stations": stations, "output_dir": tmp_path}})
    assert not list(tmp_path.iterdir())
