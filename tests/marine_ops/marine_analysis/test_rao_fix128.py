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
    assert "ISO 6954" not in html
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
    report = quality(heave(periods=(5, 10, 15, 25), amps=(.5, 1.34, .9, 1)))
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


def test_ship_oblique_limit():
    # Orcina long-wave table, slender hull at 45 degrees.
    p = math.sqrt(.5)
    sample = [60, p, 90, p, 90, 1, 0, p, 90, p, -90, 0, 180]
    assert quality(rows(45, sample)).overall_status == "FAIL"
    sample[-2] = .5
    assert quality(rows(np.int32(45), sample)).overall_status == "PASS"
    other = RAODataValidators().validate_displacement_rao_quality(
        data(rows(45, sample)), vessel_type=VesselType.SPAR
    )
    assert all(check.dof != "yaw" for check in other.phase_checks)


def test_quality_input_domains():
    valid = heave(np.int32(0), np.array([5, 10, 25], dtype=np.int32))
    assert quality(valid).overall_status == "PASS"
    for field in ("Amplitude", "Phase", "Period", "Direction"):
        for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "D"),
                    np.datetime64("2020-01-01"), 1j, "invalid"):
            value = bad if field == "Direction" else [1, bad, 1]
            report = quality(dict(valid, **{field: value}))
            assert not report.validation.is_valid, (field, bad)
            assert not report.phase_checks and not report.peak_checks
        if field != "Direction":
            assert not quality({k: v for k, v in valid.items() if k != field}).validation.is_valid
    assert not quality(rows(0, [25] + [1, 0] * 5 + [None, 0])).validation.is_valid


@pytest.mark.parametrize("unit", ["radians", "degrees"])
def test_reader_rejects_dimensionless_rotations(tmp_path, unit):
    for denominator in ("steepness", "maximum slope"):
        with pytest.raises(RAOReaderError, match="RAOWaveUnit"):
            read(tmp_path, [10] + [1, 0] * 6, RAOResponseUnits=unit, RAOWaveUnit=denominator)


@pytest.mark.parametrize("unit", ["frequency (Hz)", "frequency (rad/s)"])
def test_reader_frequency_domain(tmp_path, unit):
    for bad in (-.1, True, None, math.nan, math.inf, "invalid"):
        with pytest.raises(RAOReaderError):
            read(tmp_path, [bad] + [1, 0] * 6, WavesReferredToBy=unit)
    assert read(tmp_path, [0] + [1, 0] * 6, WavesReferredToBy=unit).frequencies[0] == 0


def test_reader_numeric_cells():
    from digitalmodel.marine_ops.marine_analysis.parsers.orcaflex_yml_parser import (
        OrcaFlexParseError, OrcaFlexYMLParser,
    )

    parse = OrcaFlexYMLParser()._parse_orcaflex_rao_structure
    sample = [np.int32(10)] + [np.int32(1), 0] * 6
    freqs, _, _ = parse({"RAOs": [rows(np.int32(0), sample)]})
    assert freqs[0] == pytest.approx(math.pi / 5)
    for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "D"),
                np.datetime64("2020-01-01"), 1j, "invalid"):
        for index in (0, 1, 2, None):
            row = sample.copy()
            if index is not None:
                row[index] = bad
            with pytest.raises((OrcaFlexParseError, TypeError, ValueError)):
                parse({"RAOs": [rows(bad if index is None else 0, row)]})


def test_quality_tolerances_and_unknown_hull():
    for field in ("amplitude_tolerance", "phase_tolerance"):
        for bad in (True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "D"),
                    np.datetime64("2020-01-01"), 1j, "invalid", -1):
            assert not quality(heave(), **{field: bad}).validation.is_valid
    report = RAODataValidators().validate_displacement_rao_quality(
        data(rows(45, [60] + [1, 0] * 6)), vessel_type=VesselType.UNKNOWN
    )
    assert all(check.dof != "yaw" for check in report.phase_checks)


def test_aqwa_lags_and_explicit_leads():
    # Aqwa Theory Manual §1.3. Following waves propagate along +x.
    lag = rows(0, [60, 1, 90, 0, 0, 1, 0, 0, 0, 1, -90, 0, 0])
    lead = rows(0, [60, 1, -90, 0, 0, 1, 0, 0, 0, 1, 90, 0, 0])
    for source in ("ship.lis", "AQWA/results", "wamit/ship.LIS"):
        assert quality(lag, source_file=source).overall_status == "PASS"
        assert quality(lead, source_file=source).overall_status == "FAIL"
    assert quality(lead, source_file="ship.lis",
                   phase_convention=PhaseConvention.ISO_6954).overall_status == "PASS"
    report = RAODataValidators().validate_displacement_rao_quality(
        data(lead, RAOPhaseConvention="leads"), source_file="ship.lis", vessel_type=VesselType.SHIP
    )
    assert report.overall_status == quality(lead, source_file="ship.3").overall_status == "PASS"


def test_quality_requires_slope_normalization():
    p = math.sqrt(.5)
    entry = rows(45, [60, p, 90, p, 90, 1, 0, p, 90, p, -90, .5, 180])
    check = RAODataValidators().validate_displacement_rao_quality
    assert check(data(entry, RAOWaveUnit="maximum slope"),
                 vessel_type=VesselType.SHIP).overall_status == "PASS"
    for unit in ("steepness", "amplitude", "invalid", None, True, np.nan):
        report = check(data(entry, RAOWaveUnit=unit), vessel_type=VesselType.SHIP)
        assert not report.validation.is_valid, unit
        assert "RAOWaveUnit" in str(report.validation.errors)
        assert not report.phase_checks and not report.peak_checks


def test_repeated_direction_cannot_hide_a_peak():
    first = heave(np.int32(0), (5, 16, 25), (.2, 1.6, 1))
    second = heave(0, (5, 10, 25), (.2, 1.4, 1))
    assert quality(first).overall_status == "FAIL"
    for entries in ((first, second), (second, first), (second, second)):
        report = quality(*entries)
        assert not report.validation.is_valid
        assert not report.peak_checks and not report.phase_checks


@pytest.mark.parametrize("reverse", [False, True])
def test_duplicate_wave_period_cannot_hide_bad_heave(reverse):
    first, peak, bad, good = [
        [t, 1, 90, 0, 0, amp, phase, 0, 0, 1, -90, 0, 0]
        for t, amp, phase in [(5, .2, 0), (10, 1.6, 0), (np.int32(25), .5, 90), (25, 1, 0)]
    ]
    beam = rows(90, *(
        [t, 0, 0, 1, 90, amp, 0, 1, 90, 0, 0, 0, 0]
        for t, amp in [(5, .2), (10, 1.6), (25, 1)]
    ))
    # The same period at a different heading is valid. Isolate each observation
    # before combining them, so a blanket rejection of the input cannot pass.
    assert quality(rows(0, first, peak, good), beam).overall_status == "PASS"
    failed = quality(rows(0, first, peak, bad), beam)
    heave_check, = (c for c in failed.phase_checks if c.dof == "heave" and c.heading == 0)
    assert (heave_check.status, heave_check.amplitude_error, heave_check.phase_error) == ("FAIL", 50, 90)

    end = (good, bad) if reverse else (bad, good)
    report = quality(rows(0, first, peak, *end), beam)
    assert report.overall_status == "UNKNOWN"
    assert not report.validation.is_valid
    assert any("Repeated wave coordinate" in error for error in report.validation.errors)
    assert not report.phase_checks and not report.peak_checks


def test_duplicate_wave_coordinates_in_nested_arrays():
    check = RAODataValidators().validate_displacement_rao_quality
    for unit, grid in (("period (s)", [5, 10, 25, 10]),
                       ("frequency (Hz)", [0, .1, .2, 0]),
                       ("frequency (rad/s)", [1, 2, 1, 3])):
        entry = heave(0, grid, (1, 1, 1, 1))
        report = check(data(entry, WavesReferredToBy=unit), vessel_type=VesselType.SHIP)
        assert not report.validation.is_valid, unit
        assert not report.phase_checks and not report.peak_checks
