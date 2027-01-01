"""ISD 995880-99999, the only ISD buoy off Congo, read and found too sparse (#7310).

Read on 2026-12-26 from the NOAA ISD yearly files
https://noaa-isd-pds.s3.amazonaws.com/data/{YEAR}/995880-99999-{YEAR}.gz for
1988 to 1998. isd-history.csv names the station "ENVIRONM BUOY 62590", country
CF, at 4.500 S 11.500 E, period 1989-09-07 to 1997-12-11. Files exist for 1989
(1 report), 1994 (3), 1997 (2) and 1998 (1); the other years return no file.
Seven FM-18 reports in ten years cannot support wind or wave statistics.
"""

from digitalmodel.data_systems.regional_metocean import load_regional_metocean


def test_west_africa_gap_records_the_isd_995880_read():
    gap = load_regional_metocean().not_established["west_africa"]
    assert "not read" not in gap.split("995880", 1)[1]
    for text in ("995880-99999", "7 reports", "1989 (1), 1994 (3), 1997 (2) and 1998 (1)",
                 "4.500 S 11.500 E", "too few"):
        assert text in gap, text
