"""The weather-window atlas records the DNV editions DNV publishes (#8421).

DNV's rules site serves DNV-OS-H101 as the October 2011 edition and
DNV-RP-H103 as the February 2014 edition (which supersedes April 2011).
No April 2014 edition of DNV-RP-H103 is served there.
"""

from pathlib import Path

from digitalmodel.parametric import refresh
from digitalmodel.parametric.atlas import Atlas

ROOT = Path(__file__).resolve().parents[2]
EXPECTED = [{"id": "DNV-OS-H101", "edition": "2011-10"},
            {"id": "DNV-RP-H103", "edition": "2014-02"}]


def test_weather_window_standards_match_publisher_editions():
    assert refresh.STANDARDS["weather_window"] == EXPECTED


def test_current_weather_window_atlas_records_the_same_editions():
    atlas = Atlas.load(ROOT / "atlases", "weather_window")
    assert atlas.provenance["standards"] == EXPECTED
    assert not refresh.refresh_status("weather-window")["stale"]
