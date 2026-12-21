"""Demo 02 prints the calculated external pressure, not fixed text (#5415, PRO-121)."""

from pathlib import Path

SOURCE = Path(__file__).resolve().parents[1] / "demo_02_wall_thickness_multicode.py"
REPORT = Path(__file__).resolve().parents[1] / "output" / "demo_02_wall_thickness_report.html"


def test_no_fixed_external_pressure_text():
    text = SOURCE.read_text(encoding="utf-8")
    assert "5.02 MPa" not in text
    assert "{p_ext_str} MPa" in text


def test_committed_report_shows_5_026_mpa():
    # 1025 kg/m^3 x 9.80665 m/s^2 x 500 m = 5.026 MPa (was written as 5.02).
    assert round(1025.0 * 9.80665 * 500.0 / 1e6, 3) == 5.026
    html = REPORT.read_text(encoding="utf-8")
    assert "P_ext = 5.026 MPa" in html and "5.02 MPa" not in html
