"""Synthetic wave cases. Reference: Orcina RAO quality checks, long-wave limit."""

import csv
import math
from types import SimpleNamespace

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.marine_analysis import rao_quality_report as output
from digitalmodel.marine_ops.marine_analysis.rao_validators import (
    PhaseConvention, RAODataValidators, VesselType,
)
from digitalmodel.marine_ops.marine_analysis.unified_rao_reader import (
    RAOReaderError, UnifiedRAOReader,
)


def data(*entries, **units):
    return {"VesselTypes": [dict(units, Draughts=[{"DisplacementRAOs": {"RAOs": list(entries)}}])]}


def quality(*entries, **options):
    return RAODataValidators().validate_displacement_rao_quality(
        data(*entries), vessel_type=VesselType.SHIP, **options
    )


def heave(direction=0, periods=(5, 10, 25), amps=(.2, 1.5, 1)):
    return dict(Direction=direction, Period=list(periods), Amplitude=list(amps),
                Phase=[0] * len(periods))


def rows(direction, *samples):
    return {"RAODirection": direction, "RAOPeriodOrFrequency, RAOSurgeAmp": list(samples)}


@pytest.mark.parametrize("heading,index,lag", [(90, 1, 90), (90, 3, 90), (0, 0, 90), (0, 4, -90)])
def test_lag(heading, index, lag, tmp_path):
    entry = rows(heading, [60] + [1, -lag] * 6)
    report = quality(entry)
    writer = output.RAOQualityReportGenerator(tmp_path)
    check = report.phase_checks[index]
    assert check.expected_phase == lag
    assert check.phase_error == 180 and check.status != "PASS"
    with writer.export_csv_summary(report).open() as stream:
        row = next(r for r in csv.reader(stream) if r and r[0] == check.dof.upper())
    assert float(row[8]) == 180 and row[9] == check.status
    assert "<td>180.0°</td>" in writer.generate_html_report(report).read_text()


@pytest.mark.parametrize("angle", [30, 45])
def test_projection(angle):
    checks = quality(rows(angle, [40, 1, 90, 0, 90] + [0, 0] * 4)).phase_checks
    for i in (0, 1, 3, 4):
        expected = (math.cos if i in (0, 4) else math.sin)(math.radians(angle))
        assert checks[i].expected_amplitude == pytest.approx(expected)
        assert checks[i].status != "PASS"


def test_lead(tmp_path):
    report = quality(rows(0, [25, 1, -90] + [0, 0] * 5), phase_convention=PhaseConvention.ISO_6954)
    html = output.RAOQualityReportGenerator(tmp_path).generate_html_report(report).read_text()
    assert "phase lead" in html and "phase lag" not in html
    assert report.phase_checks[0].status == "PASS"
    assert "<td>-90°</td>" in html.split("expectations-table")[-1].split("</tr>")[1]


@pytest.mark.parametrize("method", ["generate_html_report", "export_csv_summary"])
def test_collision(method, tmp_path, monkeypatch):
    now = output.datetime.now()
    monkeypatch.setattr(output, "datetime", SimpleNamespace(now=lambda: now))
    write = getattr(output.RAOQualityReportGenerator(tmp_path), method)
    first = write(quality(heave(periods=(5, 15, 25)), source_file="A.yml"))
    second = write(quality(heave(), source_file="B.yml"))
    assert first != second and "A.yml" in first.read_text() and "B.yml" in second.read_text()


def test_coverage(tmp_path):
    report = quality(heave(periods=(5, 10, 15)))
    html = output.RAOQualityReportGenerator(tmp_path).generate_html_report(report).read_text()
    assert "insufficient long-period coverage" in html and "15 s" in html
    assert report.overall_status == "WARNING"


def test_fractional(tmp_path):
    report = quality(heave(7.5, amps=(.5, 1.5, .7)), heave(8))
    html = output.RAOQualityReportGenerator(tmp_path).generate_html_report(report).read_text()
    assert html.count("<td>7.5°</td>") == 2 and r"HEAVE @ 7.5\u00b0" in html


@pytest.mark.parametrize("factor", [None, math.inf, math.nan])
def test_missing_factor(tmp_path, factor):
    report = quality(heave(periods=(5, 10, 15, 25), amps=(.5, 1.34, .9, math.nan)))
    report.peak_checks[0].amplification_factor = factor
    writer = output.RAOQualityReportGenerator(tmp_path)
    assert "Amp Factor: not evaluated" in writer.generate_html_report(report).read_text()
    assert ",not evaluated," in writer.export_csv_summary(report).read_text()


def test_precision(tmp_path):
    report = quality(heave(amps=(.5, 1.049, 1)))
    html = output.RAOQualityReportGenerator(tmp_path).generate_html_report(report).read_text()
    assert "Amp Factor: 1.049x" in html and "<td>1.049x</td>" in html


def read(tmp_path, *samples, **units):
    path = tmp_path / "waves.yml"
    path.write_text(yaml.safe_dump(data(rows(0, *samples), **units)))
    return UnifiedRAOReader().read(str(path)).displacement


@pytest.mark.parametrize("unit,x", [("frequency (Hz)", .1), ("frequency (rad/s)", math.pi / 5)])
def test_frequency(tmp_path, unit, x):
    result = read(tmp_path, [x] + [1, 0] * 6, WavesReferredToBy=unit)
    assert result.frequencies[0] == pytest.approx(math.pi / 5)
    assert result.heave.amplitude[0, 0] == 1


def test_radians(tmp_path):
    result = read(tmp_path, [10] + [.02, math.pi / 2] * 6,
                  RAOResponseUnits="radians", RAOPhaseUnitsConvention="radians")
    assert result.heave.amplitude[0, 0] == .02
    assert result.pitch.amplitude[0, 0] == pytest.approx(1.14591559)
    assert result.heave.phase[0, 0] == pytest.approx(90)


def test_short_row(tmp_path):
    with pytest.raises(RAOReaderError):
        read(tmp_path, [10] + [1.6, 0] * 5 + [0], [25] + [1, 0] * 6)


@pytest.mark.parametrize("combined", [False, True])
def test_grids(combined):
    entries = [heave(), heave(90, (25, 5, 16), (1, .2, 1.6))]
    if combined:
        entries = [rows(e["Direction"], *(
            [t] + [0] * 4 + [a] + [0] * 7 for t, a in zip(e["Period"], e["Amplitude"])
        )) for e in entries]
    peaks = quality(*entries).peak_checks
    assert [(p.peak_period, p.status) for p in peaks] == [(10, "PASS"), (16, "FAIL")]
    assert peaks[1].peak_frequency == pytest.approx(math.pi / 8)


@pytest.mark.parametrize("amp,phase", [(-.5, 0), (1, math.nan)])
def test_invalid_response(amp, phase):
    arrays = {name: dict(amplitude=np.array([[amp]]), phase=np.array([[phase]]))
              for name in ("surge", "sway", "heave", "roll", "pitch", "yaw")}
    case = SimpleNamespace(raos=arrays, headings=np.array([0]), frequencies=np.array([.5]))
    assert not RAODataValidators().validate_rao_data(case).is_valid
    assert arrays["heave"]["amplitude"][0, 0] == amp


@pytest.mark.parametrize("phases", [[], [0, 0], [0, 0, math.nan]])
def test_invalid_phases(phases):
    report = quality(dict(heave(), Phase=phases))
    assert not report.validation.is_valid and not report.phase_checks


def test_plateau():
    peak, = quality(heave(0, (5, 16, 18, 25), (.2, 1.5, 1.5, 1))).peak_checks
    assert peak.peak_period == 17 and peak.status == "FAIL"
