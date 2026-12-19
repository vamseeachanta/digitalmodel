# ABOUTME: Tests for MAPDL output-listing parsers using synthetic listing text
"""Synthetic listing blocks in MAPDL's fixed-width print format."""

import pytest

from digitalmodel.ansys.apdl_listing import numbers, parse_listing

LISTING = """\
 ACEL=    0.0000     -9.8100      0.0000

 *****  ANSYS SOLVE    COMMAND  *****
 *** WARNING ***                         CP =      1.000   TIME= 10:00:00
   TOTAL MASS =  1234.5
   CENTER OF MASS (X,Y,Z)=    12000.        2.5000        -0.4E-02
    NODE      FX          FY          FZ
  101   12.500     -50000.      0.0000
 TOTAL VALUES
 VALUE  -0.31416E+07-0.27183E+08-0.11111E-05  0.0000      0.0000      0.0000

 ***** SUMMATION OF TOTAL    FORCES AND MOMENTS IN THE GLOBAL COORDINATE SYSTEM *****
  FX  = -0.1234567E-05
  FY  =  -12345.67
  FZ  =  0.2000000E-04
  MX  =  0.1000000E+09
  MY  =   500000.0
  MZ  = -0.2000000E+10

 SUMMATION POINT=  0.0000      0.0000      0.0000
"""


def test_numbers_handles_trailing_dot_and_run_together_fields():
    assert numbers("12000.  2.5000 -0.4E-02") == [12000.0, 2.5, -0.004]
    assert numbers("-0.31416E+07-0.27183E+08") == [-3.1416e6, -2.7183e7]
    assert numbers("1.5D+03") == [1500.0]


def test_parse_listing_blocks():
    r = parse_listing(LISTING)
    assert r.acel == [(0.0, -9.81, 0.0)]
    assert r.solves == 1 and r.warnings == 1
    assert r.mass[0].total == 1234.5
    assert r.mass[0].cog == pytest.approx((12000.0, 2.5, -0.004))
    assert r.reaction_totals[0]["FY"] == pytest.approx(-2.7183e7)
    assert r.fsum[0]["FY"] == pytest.approx(-12345.67)
    assert r.fsum[0]["MZ"] == pytest.approx(-2.0e9)


def test_parse_listing_from_file(tmp_path):
    p = tmp_path / "run.out"
    p.write_text(LISTING, encoding="utf-8")
    assert parse_listing(p).mass[0].total == 1234.5
