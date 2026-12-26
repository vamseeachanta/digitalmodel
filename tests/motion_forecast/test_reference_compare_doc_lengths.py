"""Stated domain lengths agree with the code's GRAVITY (follow-up to #7241).

The HOS reference tests size their domains in deep-water peak wavelengths,
LAM_P = GRAVITY * Tp^2 / (2 pi) with GRAVITY = 9.80665 m/s^2 and Tp = 10 s,
so LAM_P = 156.078 m. A figure worked out with g = 9.81 (156.13 m) is wrong.
These checks read the stated figures from the doc and from the test comments
and recompute them from the constant the code uses.
"""

import math
import re
from pathlib import Path

from digitalmodel.motion_forecast.models import GRAVITY

TP = 10.0
LAM_P = GRAVITY * TP**2 / (2.0 * math.pi)
ROOT = Path(__file__).resolve().parents[2]
DOC = ROOT / "src/digitalmodel/motion_forecast/docs/reference-compare.md"
HOS_TESTS = (
    Path(__file__).with_name("test_reference_compare_hos.py"),
    Path(__file__).with_name("test_reference_compare_hos2d.py"),
)


def test_peak_wavelength_value():
    # 9.80665 * 100 / (2 pi) = 156.0777 m; 16 x = 2497.24 m; 4 x = 624.31 m.
    assert math.isclose(LAM_P, 156.0777, abs_tol=1e-4)


def test_doc_long_crested_domain_length():
    text = " ".join(DOC.read_text(encoding="utf-8").split())
    found = re.findall(r"(\d+) peak wavelengths long \((\d+) m\)", text)
    assert found, "doc no longer states the long-crested domain length"
    for count, metres in found:
        assert int(metres) == round(int(count) * LAM_P), (count, metres)


def test_doc_short_crested_domain_length():
    text = " ".join(DOC.read_text(encoding="utf-8").split())
    found = re.findall(r"(\d+) x (\d+) peak wavelengths \((\d+) m square\)", text)
    assert found, "doc no longer states the short-crested domain size"
    for mx, my, metres in found:
        assert mx == my, (mx, my)
        assert int(metres) == round(int(mx) * LAM_P), (mx, metres)


def test_test_comments_peak_wavelength():
    for path in HOS_TESTS:
        found = re.findall(
            r"#\s*([\d.]+) m deep-water peak wavelength",
            path.read_text(encoding="utf-8"),
        )
        assert found, path.name
        for stated in found:
            assert float(stated) == round(LAM_P, 2), (path.name, stated)
