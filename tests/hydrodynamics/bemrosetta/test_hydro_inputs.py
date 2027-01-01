"""Regression cases for AQWA tables, passive radiation and vessel exports."""

import csv
from pathlib import Path
from types import SimpleNamespace as NS

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.bemrosetta.cli import cli, _collect_coefficient_findings
from digitalmodel.hydrodynamics.bemrosetta.converters import OrcaFlexConverter
from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import (
    ConverterError,
    ParserError,
)
from digitalmodel.hydrodynamics.bemrosetta.models.qtf_data import (
    QTFComponent,
    QTFData,
    QTFType,
)
from digitalmodel.hydrodynamics.bemrosetta.parsers import AQWAParser, QTFParser
from digitalmodel.hydrodynamics.bemrosetta.validators import (
    CausalityChecker,
    CoefficientValidator,
)
from digitalmodel.hydrodynamics.bemrosetta.validators.causality_checker import (
    kramers_kronig_added_mass,
    kramers_kronig_error,
)


def coefficients(n=4):
    w = np.arange(1, n + 1) / 2
    return NS(
        added_mass=NS(matrices=[NS(frequency=f, matrix=1e5 * np.eye(6)) for f in w]),
        damping=NS(matrices=[NS(frequency=f, matrix=np.zeros((6, 6))) for f in w]),
        raos=None,
    )


@pytest.mark.parametrize("coupled", [False, True])
def test_cli_passivity(coupled):
    b = np.diag([-500, 1000, 1000, 1e6, 1e6, 1e6])
    if coupled:
        b = 1000 * np.eye(6)
        b[0, 2] = b[2, 0] = 1500
        v = np.array([1, 0, -1, 0, 0, 0])
        assert v @ b @ v == -1000
    data = NS(added_mass={1: np.eye(6)}, damping={1: b}, raos={})
    assert _collect_coefficient_findings(data, strict=True)[0]


def test_dissipation():
    data = coefficients()
    b = data.damping.matrices[0].matrix
    b[:2, :2] = [[100, 150], [150, 100]]
    v = np.array([1, -1, 0, 0, 0, 0])
    assert v @ b @ v / 2 == -50
    assert not CoefficientValidator().is_valid(data)
    b[0, 1] = b[1, 0] = 100
    assert CoefficientValidator().is_valid(data)


def test_two_bodies():
    data = coefficients()
    data.damping.matrices[0].matrix = np.diag([1e5] * 6 + [-100] + [100] * 5)
    assert not CoefficientValidator().is_valid(data)


@pytest.mark.parametrize("freq", [np.nan, None, True, "bad", -1])
@pytest.mark.parametrize("kind", ["added_mass", "damping"])
def test_frequency(kind, freq):
    data = coefficients()
    getattr(data, kind).matrices[0].frequency = freq
    assert not CoefficientValidator().is_valid(data)


def test_limit():
    data = coefficients()
    limit = NS(frequency=np.inf, matrix=np.eye(6))
    data.added_mass.infinite_frequency = limit
    assert CoefficientValidator().is_valid(data)
    limit.matrix[2, 2] = np.nan
    assert not CoefficientValidator().is_valid(data)


@pytest.mark.parametrize("tol", [np.nan, True, -0.01, 1])
def test_tolerance(tol):
    with pytest.raises(ValueError):
        CoefficientValidator(tolerance=tol)


def test_short_grid():
    data = coefficients(2)
    data.damping.matrices[0].matrix[0, 0] = np.nan
    assert not CausalityChecker().is_valid(data)


def test_surge_residual():
    data = coefficients()
    for i, m in enumerate(data.added_mass.matrices):
        m.matrix[0, 0] += 1000 * (i >= 2)
        m.matrix[4, 4] = 2e10 if i == 0 else 1e10
    report = CausalityChecker().validate(data)
    assert report.metrics["kk_error_surge-surge"] == 500 / 1000
    assert any("surge-surge" in warning for warning in report.warnings)


@pytest.mark.parametrize("b", [np.zeros(3), np.zeros(5), np.zeros((4, 1))])
def test_grid_shape(b):
    w = np.arange(1, 5) / 2
    with pytest.raises(ValueError, match="one-dimensional"):
        kramers_kronig_error(w, np.ones(4), b)
    with pytest.raises(ValueError, match="one-dimensional"):
        kramers_kronig_added_mass(w, b)


def test_lis_headings(sample_aqwa_file):
    parsed = AQWAParser().parse(sample_aqwa_file)
    assert len(parsed.raos) == 15
    assert parsed.headings == [0, 90, 180]


def test_lis_displacements_across_page_headers():
    path = (
        Path(__file__).resolve().parents[3]
        / "docs/domains/orcawave/L03_ship_benchmark/source_data/aqwa/001_SHIP_RAOS_REV2.LIS"
    )
    parsed = AQWAParser().parse(path)
    # Each direction from -180 to 180 in 45 degree steps has ten periods.
    assert parsed.headings == list(range(-180, 181, 45))
    assert len(parsed.raos) == 10 * len(parsed.headings)
    assert parsed.raos[0.286, -180]["surge"] == (0.8926, -90.20)


def test_cli_coverage(sample_aqwa_file):
    result = CliRunner().invoke(cli, ["info", str(sample_aqwa_file)])
    assert "Number of Headings: 3\n" in result.output


def test_preserve_exports(tmp_path, sample_aqwa_file):
    path = tmp_path / "case.lis"
    path.write_text(sample_aqwa_file.read_text())
    args = ["convert", str(path), "-o", str(tmp_path)]
    assert CliRunner().invoke(cli, args).exit_code == 0
    before = {p: p.read_bytes() for p in tmp_path.glob("*.csv")}
    assert len(before) == 3
    path.write_text(path.read_text().split("R.A.O.S-VARIATION")[0])
    assert CliRunner().invoke(cli, args).exit_code == 1
    assert all(p.read_bytes() == data for p, data in before.items())


LIS = """WATER DEPTH = 1.5E+02
R.A.O.S-VARIATION WITH WAVE PERIOD/FREQUENCY
  6.283 1.0 90 1 20 2 30 .8 0 .3 80 .2 10 .1 15
"""


def test_depth(tmp_path):
    path = tmp_path / "case.lis"
    path.write_text(LIS)
    parser = AQWAParser()
    parser.parse(path)
    assert parser.metadata.water_depth == 150


def test_corrupt_row(tmp_path):
    path = tmp_path / "case.lis"
    path.write_text(LIS + "  6.283 1.0 0 0.75 2 3 4 5 6 7 8 9 10 11 NaN\n")
    with pytest.raises(ParserError):
        AQWAParser().parse(path)


def test_qtf_headings(sample_qtf_file):
    data = QTFParser().parse(sample_qtf_file)
    assert len(data.components) == 12
    assert list(data.headings) == [0, 180]


def test_incomplete_block(tmp_path):
    path = tmp_path / "case.qtf"
    path.write_text(
        "DIFFERENCE\nFREQ1=0.5\nDOF=1 HEADING=0\nDOF=3 HEADING=0 REAL=9 IMAG=0"
    )
    with pytest.raises(ParserError):
        QTFParser().parse(path)


def test_frequency_exponent(tmp_path):
    path = tmp_path / "case.qtf"
    path.write_text("DIFFERENCE\nFREQ1=5.0E-1\nDOF=1 HEADING=0 REAL=3 IMAG=0")
    assert list(QTFParser().parse(path).frequencies) == [0.5]


DIFF = QTFType.DIFFERENCE_FREQUENCY
VESSEL = NS(phase_convention="iso_lead")


def test_drift_axes():
    component = QTFComponent(
        0,
        0,
        DIFF,
        np.array([0.5, 0.8]),
        np.array([0.8, 1.1]),
        np.array([[3, 4], [9, 5]]),
        np.zeros((2, 2)),
    )
    with pytest.raises(ValueError):
        component.get_mean_drift()


def converter(kind=DIFF, include=True):
    w = np.array([1.0])
    headings = np.array([0.0, 0.05])
    components = [
        QTFComponent(i, h, kind, w, w, np.array([[a]]), np.zeros((1, 1)))
        for h, a in zip(headings, [2.0, 5.0])
        for i in range(6)
    ]
    obj = OrcaFlexConverter(rao_origin=(0, 0, 0), include_qtf=include)
    obj.set_qtf_data(
        QTFData(kind, components=components, frequencies=w, headings=headings)
    )
    return obj


@pytest.mark.parametrize("kind,include", [(QTFType.SUM_FREQUENCY, True), (DIFF, False)])
def test_drift_effect(kind, include):
    vessel = converter(kind, include)._build_vessel_yaml(VESSEL, "case")["VesselType"]
    assert vessel["IncludedEffects"]["WaveDrift"] == "None"


@pytest.mark.parametrize("phase", [np.nan, np.pi / 2])
def test_qtf_before_write(tmp_path, phase):
    obj = converter()
    obj._qtf_data.components[0].phase[:] = phase
    path = tmp_path / "case_qtf.csv"
    path.write_text("saved")
    with pytest.raises(ConverterError):
        obj._export_qtf(tmp_path, "case")
    assert path.read_text() == "saved"


def test_close_headings(tmp_path):
    path = converter()._export_qtf(tmp_path, "case")
    with path.open() as f:
        assert [float(r["Surge_Re"]) for r in csv.DictReader(f)] == [2, 5]


@pytest.mark.parametrize("origin", ["100", [True, 0, 0]])
def test_origin(origin):
    with pytest.raises(ConverterError):
        OrcaFlexConverter(rao_origin=origin)._build_vessel_yaml(VESSEL, "case")


def test_separate_sum_export(tmp_path):
    obj = converter(QTFType.SUM_FREQUENCY)
    obj._qtf_data.components[0].phase[:] = np.pi / 2
    path = obj._export_qtf(tmp_path, "case")
    assert path.name == "case_sum_qtf.csv"
    with path.open() as f:
        assert float(next(csv.DictReader(f))["Surge_Im"]) == pytest.approx(2.0)


def test_reciprocal_terms(tmp_path, sample_qtf_file):
    data = QTFParser().parse(sample_qtf_file)
    data.components[0].phase[0, 1] += np.pi / 2
    obj = OrcaFlexConverter()
    obj.set_qtf_data(data)
    with pytest.raises(ConverterError, match="conjugate"):
        obj._export_qtf(tmp_path, "case")
    assert not (tmp_path / "case_qtf.csv").exists()


def test_truncated_heading_preserves_exports(sample_aqwa_file, tmp_path):
    path = tmp_path / "case.lis"
    lines = sample_aqwa_file.read_text().splitlines()
    i = next(i for i, line in enumerate(lines) if "0.300     90.00" in line)
    lines[i] = ("20.94 0.300 90.00 8.0E-3 5.00 0.8500 85.00 0.9500 87.00 "
                "0.1500 60.00 0.0100 5.00 0.0800")
    path.write_text("\n".join(lines))
    saved = tmp_path / "case_raos.csv"
    saved.write_text("saved")
    result = CliRunner().invoke(cli, ["convert", str(path), "-o", str(tmp_path)])
    assert result.exit_code == 1 and "RAO" in result.output
    assert list(tmp_path.glob("*.csv")) == [saved]
    assert saved.read_text() == "saved"


@pytest.mark.parametrize("row", [
    "  3.142 2.0 0 1 20 2 30 .8 0 .3 80 .2 10 .1",  # heading present, no yaw phase
    "  6.283 1.0 90 2 20 2 30 .8 0 .3 80 .2 10 .1 15",  # duplicate key
    "  NaN 2.0 90 1 20 2 30 .8 0 .3 80 .2 10 .1 15",
    "  NaN NaN 90 1 20 2 30 .8 0 .3 80 .2 10 .1 15",
])
def test_ambiguous_or_duplicate_rao(tmp_path, row):
    path = tmp_path / "case.lis"
    path.write_text(LIS + row + "\n")
    with pytest.raises(ParserError, match="RAO"):
        AQWAParser().parse(path)


def test_asymmetric_sum_rejected_before_either_export(tmp_path, sample_aqwa_file):
    path = tmp_path / "case.qtf"
    path.write_text("SUM\nFREQ1=0.5 1\n" + "".join(
        f"DOF={i} HEADING=0 REAL=1 2 8 4 IMAG=0 0 0 0\n" for i in range(1, 7)
    ))
    saved = tmp_path / "case_sum_qtf.csv"
    saved.write_text("saved")
    args = ["convert", str(sample_aqwa_file), "-n", "case", "-o", str(tmp_path),
            "--qtf", str(path), "--no-validate"]
    result = CliRunner().invoke(cli, args)
    assert result.exit_code == 1 and "symmetric" in result.output
    assert list(tmp_path.glob("*.csv")) == [saved]
    assert saved.read_text() == "saved"
    obj = OrcaFlexConverter()
    obj.set_qtf_data(QTFParser().parse(path))
    with pytest.raises(ConverterError, match="symmetric"):
        obj._export_qtf(tmp_path, "case")
    assert saved.read_text() == "saved"


@pytest.mark.parametrize("count,imag", [(1, "2"), (1, "0"), (6, "2"), (6, "0bad")])
def test_cli_rejects_invalid_difference_before_writing(
    tmp_path, sample_aqwa_file, count, imag
):
    path = tmp_path / "case.qtf"
    path.write_text("DIFFERENCE\nFREQ1=0.5\n" + "".join(
        f"DOF={i+1} HEADING=0 REAL=0 IMAG={imag}\n" for i in range(count)
    ))
    saved = tmp_path / "case_qtf.csv"
    saved.write_text("saved")
    result = CliRunner().invoke(cli, [
        "convert", str(sample_aqwa_file), "-n", "case", "-o", str(tmp_path),
        "--qtf", str(path),
    ])
    assert result.exit_code == 1 and "QTF" in result.output
    assert list(tmp_path.glob("*.csv")) == [saved]
    assert saved.read_text() == "saved"


@pytest.mark.parametrize("bad", [
    True, np.bool_(False), np.ma.masked, np.nan, None, np.timedelta64(1, "s"),
    np.datetime64("2020-01-01"), 1 + 0j, "1", "invalid",
])
def test_qtf_export_rejects_coerced_fields(tmp_path, bad):
    for field in ("frequencies", "headings", "frequencies_1", "frequencies_2",
                  "amplitude", "phase", "heading", "dof"):
        obj = converter()
        data = obj._qtf_data
        component = data.components[0]
        target = data if field in ("frequencies", "headings") else component
        old = getattr(target, field)
        if isinstance(old, np.ndarray):
            bad_array = old.astype(object)
            bad_array.flat[0] = bad
            setattr(target, field, bad_array)
        else:
            setattr(target, field, bad)
        with pytest.raises(ConverterError):
            obj._export_qtf(tmp_path, "case")
        assert not (tmp_path / "case_qtf.csv").exists()


def test_qtf_export_rechecks_matrix_shape_and_mask(tmp_path):
    obj = converter(QTFType.SUM_FREQUENCY)
    component = obj._qtf_data.components[0]
    component.dof = np.int32(0)
    component.amplitude = np.array([[2]], dtype=np.int32)
    assert obj._export_qtf(tmp_path, "valid").exists()
    for invalid in (np.ma.masked_all((1, 1)), np.empty((1, 0))):
        component.amplitude = invalid
        with pytest.raises(ConverterError):
            obj._export_qtf(tmp_path, "case")
        assert not (tmp_path / "case_qtf.csv").exists()


@pytest.mark.parametrize("kind", ["added_mass", "damping"])
def test_matrix_inputs_refuse_time_and_missing_columns(kind):
    data = coefficients()
    matrix = getattr(data, kind).matrices[0]
    matrix.frequency = np.int32(1)
    assert CoefficientValidator().is_valid(data)
    matrix.frequency = np.timedelta64(1, "s")
    assert not CoefficientValidator().is_valid(data)
    matrix.frequency = np.int32(1)
    matrix.matrix = np.ma.array(matrix.matrix, mask=False)
    matrix.matrix.mask[:, 0] = True
    assert not CoefficientValidator().is_valid(data)
    matrix.matrix = np.ones((6, 5))
    assert not CoefficientValidator().is_valid(data)


def test_time_is_not_a_tolerance():
    with pytest.raises(ValueError):
        CoefficientValidator(tolerance=np.timedelta64(0, "s"))


def test_origin_rejects_time_and_mask():
    for origin in ([np.timedelta64(1, "s"), 0, 0], np.ma.array([0, 1, 2], mask=[0, 1, 0])):
        with pytest.raises(ConverterError):
            OrcaFlexConverter(rao_origin=origin)._build_vessel_yaml(VESSEL, "case")


def test_qtf_refuses_malformed_dof(tmp_path):
    path = tmp_path / "bad.qtf"
    path.write_text("SUM\nFREQ1=1\nDOF=1.5 HEADING=0 REAL=2 IMAG=1\n")
    with pytest.raises(ParserError):
        QTFParser().parse(path)


QTF_MOTIONS = "".join(
    f"DOF={i} HEADING=0 REAL={i} IMAG=0\n" for i in range(1, 7)
)


@pytest.mark.parametrize("declaration", [
    "NHEADING: 2", "NHEADING: 2\nHEADINGS: 0", "NFREQ1=2", "NFREQ2 2",
    "NFREQ: 2", "NHEADING: 1.5", "NHEADING: NaN", "NHEADING: 1 extra",
    "NHEADING: 1\nNHEADING: 2", "NHEADING:",
])
def test_qtf_axis_count_before_exports(tmp_path, sample_aqwa_file, declaration):
    path = tmp_path / "case.qtf"
    path.write_text(f"DIFFERENCE\n{declaration}\nFREQ1: 0.5\n" + QTF_MOTIONS)
    saved = tmp_path / "case_qtf.csv"
    saved.write_text("saved")
    args = ["convert", str(sample_aqwa_file), "-n", "case", "-o", str(tmp_path),
            "--qtf", str(path), "--no-validate"]
    result = CliRunner().invoke(cli, args)
    assert result.exit_code == 1 and "QTF" in result.output
    assert list(tmp_path.glob("*.csv")) == [saved]
    assert saved.read_text() == "saved"
    obj = OrcaFlexConverter()
    with pytest.raises(ParserError, match="QTF"):
        obj.set_qtf_data(QTFParser().parse(path))
        obj._export_qtf(tmp_path, "case")
    assert saved.read_text() == "saved"


@pytest.mark.parametrize("record", [
    "FREQUENCIES: 0.5", "FREQUENCY=5D-1", "FREQ\n  .5",
    "FREQUENCY DOMAIN QTF\nFREQUENCIES: 0.5",
])
def test_qtf_title_is_not_a_numeric_record(tmp_path, record):
    path = tmp_path / "case.qtf"
    path.write_text(f"DIFFERENCE FREQUENCY QTF\n{record}\nNHEADING: 1\n" + QTF_MOTIONS)
    data = QTFParser().parse(path)
    assert list(data.frequencies) == [0.5]
    assert list(data.headings) == [0]
    assert len(data.components) == 6
    obj = OrcaFlexConverter(rao_origin=(0, 0, 0))
    obj.set_qtf_data(data)
    with obj._export_qtf(tmp_path, "case").open() as f:
        assert float(next(csv.DictReader(f))["Yaw_Re"]) == 6


@pytest.mark.parametrize("record", [
    "HEADINGS:", "HEADINGS: 0\n  90bad", "FREQ2:", "FREQ2: 0.5_0",
    "HEADINGS: 0\n  NaN", "FREQ1: 0.6", "FREQ2 bad", "HEADINGS bogus",
])
def test_qtf_missing_or_malformed_axis(tmp_path, record):
    path = tmp_path / "case.qtf"
    path.write_text(f"DIFFERENCE\nFREQ1: 0.5\n{record}\n" + QTF_MOTIONS)
    with pytest.raises(ParserError):
        QTFParser().parse(path)
