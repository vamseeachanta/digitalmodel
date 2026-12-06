"""M-T report regressions for #4277 items 12, 38 and 40."""

import re

import pytest

from digitalmodel.structural.analysis import wall_thickness_mt_report as report
from digitalmodel.structural.analysis.wall_thickness import (
    DesignCode,
    PipeGeometry,
    PipeMaterial,
)


@pytest.fixture
def geometry():
    return PipeGeometry(outer_diameter=0.27305, wall_thickness=0.02144, corrosion_allowance=0.001)


@pytest.fixture
def material():
    return PipeMaterial(grade="X65", smys=448e6, smts=531e6)


def _row(html, label):
    match = re.search(rf"<strong>{label}</strong>.*?</tr>", html, re.S)
    assert match, f"no {label} row"
    return match.group(0)


def test_item12_report_rejects_explicit_unsupported_edition(geometry, material):
    with pytest.raises(ValueError, match="Unsupported edition 1800"):
        report.generate_mt_report(
            geometry, material, 20e6, 10e6, code=DesignCode.DNV_ST_F201, edition=1800,
        )


def test_item12_report_keeps_supported_edition(geometry, material):
    html = report.generate_mt_report(
        geometry, material, 20e6, 10e6, code=DesignCode.API_RP_1111, edition=2015,
    )
    assert "(2015)" in html


@pytest.mark.parametrize("edition", [2021, None])
def test_f201_report_retains_pressure_checks_and_withholds_envelopes(
    geometry, material, tmp_path, edition,
):
    path = tmp_path / "report.html"
    html = report.generate_mt_report(
        geometry, material, 20e6, 10e6, code=DesignCode.DNV_ST_F201,
        edition=edition, output_path=path,
    )
    assert path.read_text(encoding="utf-8") == html
    assert "<h1>DNV-ST-F201 (2021)" in html
    assert "Pressure-Only Checks (DNV-ST-F201 (2021))" in html
    assert re.search(r"<strong>Pressure[ _]Containment</strong>", html)
    assert "No qualified condition table" in html
    for text in ("Normal Operating", "Key Points Summary", "Envelope Data", "Plotly.newPlot"):
        assert text not in html


def test_item38_key_points_use_lowest_listed_factor(geometry, material, monkeypatch):
    seen = {}
    original = report._compute_key_points

    def spy(T_y, M_p, A, Z, sigma_h, sigma_allow):
        seen["sigma_allow"] = sigma_allow
        return original(T_y, M_p, A, Z, sigma_h, sigma_allow)

    monkeypatch.setattr(report, "_compute_key_points", spy)
    report.generate_mt_report(geometry, material, 20e6, 10e6, code=DesignCode.DNV_ST_F101)
    lowest = min(c["f_d"] for c in report.DNV_ST_F101_CONDITIONS)
    # Regression input only. DNV-ST-F101 (2021), section 5.4.6, uses a
    # combined-loading criterion. Its applicability to this multiplier is unverified.
    assert lowest == 0.665
    assert seen["sigma_allow"] == pytest.approx(lowest * material.smys, rel=1e-12)


def test_item38_sensitivity_chart_names_most_restrictive_condition(geometry, material):
    html = report.generate_mt_report(geometry, material, 20e6, 10e6, code=DesignCode.DNV_ST_F101)
    assert "High Safety Class Envelope" in html
    assert "Low Safety Class Envelope" not in html
    assert "screening assumptions" in html


def test_item40_hoop_row_shows_applied_factor_not_utilisation(geometry, material):
    html = report.generate_mt_report(geometry, material, 0.0, 0.0, code=DesignCode.API_RP_2RD)
    row = _row(html, "Hoop Stress")
    capacity, factor, allowable, demand, utilisation = map(
        float, re.findall(r"<td>([\d.]+)</td>", row),
    )
    assert capacity == material.smys / 1e6
    assert factor == 0.60
    assert allowable == pytest.approx(capacity * factor)
    assert demand == utilisation == 0
    assert "hoop factor is a screening assumption" in html


def test_item40_missing_factor_is_not_printed_as_zero(geometry, material):
    html = report.generate_mt_report(geometry, material, 20e6, 10e6, code=DesignCode.DNV_ST_F101)
    row = _row(html, "Collapse")
    assert "<td>n/a</td>" in row
    assert "<td>0.00</td>" not in row
