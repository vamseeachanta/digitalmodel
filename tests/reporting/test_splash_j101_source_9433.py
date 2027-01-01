"""Pin the DNV-OS-J101 splash-zone rates of the code_sensitivity report to the source (#7108, PR 9433).

Source read on 2026-12-30 from DNV's rules site:
https://rules.dnv.com/docs/pdf/DNVPM/codes/docs/2007-10/Os-J101.pdf
DNV-OS-J101, October 2007, Sec. 11 B200 (splash zone), item 205, guidance note, p. 101:
"In the North Sea, it can generally be assumed that the corrosion rate in the
splash zone is in the range 0.3 to 0.5 mm per year." The same note says that when
corrosion allowance is combined with surface protection, "the reducing effect of
the surface protection on the corrosion rate shall not be taken into account".

The clause gives a rate. It gives no formula for the allowance. Rate x design life
(coating credit 0) is the register's method and stays assumed in the report.
"""

import importlib.util
from pathlib import Path

import pytest

ROOT = Path(__file__).resolve().parents[2]
SCRIPT = ROOT / "scripts/reports/build_code_sensitivity_module_report.py"
REPORT = ROOT / "docs/reports/modules/code_sensitivity"

J101_LOW = "DNV-OS-J101 (2007), lower bound 0.3 mm/yr"
J101_HIGH = "DNV-OS-J101 (2007), upper bound 0.5 mm/yr"


def builder():
    spec = importlib.util.spec_from_file_location("code_sensitivity_report_9433", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


def test_register_holds_the_2007_guidance_rates():
    from digitalmodel.corrosion_allowance.sources import load_register

    register = load_register()
    low, high = register["j101.rate.splash_low"], register["j101.rate.splash_high"]
    assert (low.value, high.value) == (0.3, 0.5)
    assert low.unit == high.unit == "mm/yr"
    for entry in (low, high):
        assert entry.clause.startswith("Sec. 11 B200")
        assert "North Sea" in entry.clause


@pytest.mark.parametrize(("code", "rate"), [(J101_LOW, 0.3), (J101_HIGH, 0.5)])
def test_dnv_rows_use_the_source_rate_without_coating_credit(code, rate):
    rows = {row["code"]: row for row in builder().calculate_splash()["codes"]}
    row = rows[code]
    assert row["rate_mm_per_yr"] == rate
    # Sec. 11 B205 guidance: surface protection does not reduce the rate.
    assert row["coating_credit_yr"] == 0.0
    # 25-year design life: 0.3 x 25 = 7.5 mm and 0.5 x 25 = 12.5 mm.
    assert row["value"] == pytest.approx(rate * 25.0, abs=1e-12)
    assert row["basis"].startswith("Assumed for this example")


def test_report_keeps_the_allowance_method_assumed():
    page = (REPORT / "index.html").read_text(encoding="utf-8")
    row = page.split("Sec. 11 B200 splash-zone rate")[1].split("</tr>")[0]
    assert "0.3 to 0.5" in row and "assumed" in row
