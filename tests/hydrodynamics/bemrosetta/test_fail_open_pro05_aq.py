"""Fail-closed regressions for BEMRosetta findings AQ-01 to AQ-08 (issue #4979).

Each test uses small synthetic inputs. Before the fix, every case below was
accepted (valid verdict, exit code 0, silent truncation or a zero/positive
placeholder value).
"""

import csv
from types import SimpleNamespace as NS

import numpy as np
import pytest
from click.testing import CliRunner

from digitalmodel.hydrodynamics.bemrosetta.cli import cli
from digitalmodel.hydrodynamics.bemrosetta.converters.to_orcaflex import (
    OrcaFlexConverter,
)
from digitalmodel.hydrodynamics.bemrosetta.core.exceptions import (
    ConverterError,
    ParserError,
)
from digitalmodel.hydrodynamics.bemrosetta.models.qtf_data import (
    QTFComponent,
    QTFData,
    QTFType,
)
from digitalmodel.hydrodynamics.bemrosetta.parsers.aqwa_parser import AQWAParser
from digitalmodel.hydrodynamics.bemrosetta.parsers.qtf_parser import QTFParser
from digitalmodel.hydrodynamics.bemrosetta.validators import (
    CausalityChecker,
    CoefficientValidator,
    validate_coefficients,
)


def _matrix_set(freqs, func):
    return NS(matrices=[NS(frequency=float(w), matrix=func(w)) for w in freqs])


W20 = np.linspace(0.2, 2.0, 20)


def _causality_case(name):
    added = _matrix_set(W20, lambda w: 1e6 * np.sin(10 * w) * np.eye(6))
    if name == "non_causal":
        return NS(
            added_mass=added, damping=_matrix_set(W20, lambda w: -1e6 * np.eye(6))
        )
    if name == "damping_missing":
        return NS(added_mass=added, damping=None)
    if name == "two_frequencies":
        w2 = W20[:2]
        return NS(
            added_mass=_matrix_set(w2, lambda w: 1e6 * np.eye(6)),
            damping=_matrix_set(w2, lambda w: 1e5 * np.eye(6)),
        )
    if name == "nan_damping":
        return NS(
            added_mass=added,
            damping=_matrix_set(W20, lambda w: np.full((6, 6), np.nan)),
        )
    if name == "mismatched_grid":
        return NS(
            added_mass=added, damping=_matrix_set(W20[:5], lambda w: 1e5 * np.eye(6))
        )
    raise KeyError(name)


@pytest.mark.parametrize(
    "case",
    [
        "damping_missing",
        "nan_damping",
        "mismatched_grid",
    ],
)
def test_aq01_causality_checker_never_passes_unevaluated_data(case):
    report = CausalityChecker().validate(_causality_case(case))
    assert report.is_valid is False
    assert report.errors


# Review finding 3: the Kramers-Kronig relation on a truncated grid is a rough
# indicator, so a violation or a grid too short to evaluate is reported as a
# warning (it is never silently dropped).
def test_aq01_causality_violation_is_reported_as_rough_indicator_warning():
    report = CausalityChecker().validate(_causality_case("non_causal"))
    assert any(
        "Kramers-Kronig indicator for heave-heave" in w and "rough indicator" in w
        for w in report.warnings
    )
    assert report.metrics["kk_error_heave-heave"] > CausalityChecker().tolerance


def test_aq01_causality_two_frequencies_reported_not_evaluated():
    report = CausalityChecker().validate(_causality_case("two_frequencies"))
    assert any("not evaluated" in w for w in report.warnings)
    assert not any(k.startswith("kk_error") for k in report.metrics)


@pytest.mark.parametrize("count", [2, 4])
def test_causality_missing_object_column_is_invalid_even_on_short_grid(count):
    frequencies = [0.5, 1.0, 1.5, 2.0][:count]
    results = NS(
        added_mass=_matrix_set(frequencies, lambda w: 100 * np.eye(6)),
        damping=_matrix_set(frequencies, lambda w: np.zeros((6, 6))),
    )
    last = results.damping.matrices[-1]
    last.matrix = last.matrix.astype(object)
    checker = CausalityChecker()
    control = checker.validate(results)
    assert control.is_valid
    if count == 4:
        # Constant mass and zero damping give zero residual.
        assert control.metrics["kk_error_heave-heave"] == 0.0
    else:
        assert any("not evaluated" in w for w in control.warnings)

    last.matrix[:, 2] = None
    report = checker.validate(results)
    assert not report.is_valid
    assert any("coefficient" in error for error in report.errors)
    assert not report.metrics


def _coeff_case(name):
    freqs = [0.3, 0.6]
    pos_am = _matrix_set(freqs, lambda w: 1e6 * np.eye(6))
    pos_b = _matrix_set(freqs, lambda w: 1e5 * np.eye(6))
    if name == "negative_damping":
        return NS(
            added_mass=pos_am,
            damping=_matrix_set(freqs, lambda w: -1e6 * np.eye(6)),
            raos=None,
        )
    if name == "all_missing":
        return NS(added_mass=None, damping=None, raos=None)
    if name == "empty_sets":
        return NS(added_mass=NS(matrices=[]), damping=NS(matrices=[]), raos=None)
    if name == "negative_rao":
        surge = NS(magnitude=np.array([[-5.0], [-1.0]]), phase=np.zeros((2, 1)))
        raos = NS(surge=surge, sway=None, heave=None, roll=None, pitch=None, yaw=None)
        return NS(added_mass=pos_am, damping=pos_b, raos=raos)
    raise KeyError(name)


@pytest.mark.parametrize(
    "case", ["negative_damping", "all_missing", "empty_sets", "negative_rao"]
)
def test_aq02_coefficient_validator_rejects_nonphysical_or_missing(case):
    assert CoefficientValidator().is_valid(_coeff_case(case)) is False


@pytest.mark.parametrize("kind", ["added_mass", "damping"])
def test_aq02_rotational_scale_does_not_hide_negative_translation(kind):
    # Codex review of #5002: with diagonal [-100, 100, 100, 1e8, 1e8, 1e8]
    # a whole-matrix tolerance (1e6) hid the negative surge term. The
    # tolerance is taken per block of comparable (same-unit) coefficients.
    freqs = [0.3, 0.6]
    mixed = _matrix_set(freqs, lambda w: np.diag([-100.0, 100, 100, 1e8, 1e8, 1e8]))
    positive = _matrix_set(freqs, lambda w: np.diag([100.0, 100, 100, 1e8, 1e8, 1e8]))
    results = NS(
        added_mass=mixed if kind == "added_mass" else positive,
        damping=mixed if kind == "damping" else positive,
        raos=None,
    )
    report = CoefficientValidator().validate(results)
    assert report.is_valid is False
    clean = CoefficientValidator().validate(
        NS(added_mass=positive, damping=positive, raos=None)
    )
    assert clean.is_valid is True


def test_aq02_validate_coefficients_checks_added_mass_sign_by_default():
    freqs = [0.3, 0.6]
    results = NS(
        added_mass=_matrix_set(freqs, lambda w: -1e6 * np.eye(6)),
        damping=_matrix_set(freqs, lambda w: 1e5 * np.eye(6)),
        raos=None,
    )
    report = validate_coefficients(results)
    assert report.is_valid is False


def _lis_rows(n, value_fmt):
    rows = []
    for k in range(n):
        w = 0.1 + 0.02 * k
        rows.append(
            f"   {2 * np.pi / w:8.3f} {w:8.4f} "
            + " ".join(value_fmt(k) for _ in range(12))
        )
    return rows


def _write_lis(path, am_rows, damp_rows):
    path.write_text(
        "AQWA 2023\nWATER DEPTH = 100.0\n"
        "ADDED MASS-VARIATION WITH WAVE PERIOD/FREQUENCY\n"
        + "\n".join(am_rows)
        + "\n\nDAMPING-VARIATION WITH WAVE PERIOD/FREQUENCY\n"
        + "\n".join(damp_rows)
        + "\n"
    )
    return path


@pytest.fixture
def negative_lis(tmp_path):
    rows = _lis_rows(5, lambda k: f"{-1.0e6:.4E}")
    return _write_lis(tmp_path / "neg.LIS", rows, rows)


def test_aq03_cli_validate_fails_negative_coefficients(negative_lis):
    result = CliRunner().invoke(cli, ["validate", str(negative_lis)])
    assert result.exit_code != 0
    assert "Validation passed" not in result.output


def test_aq03_cli_convert_validates_by_default(negative_lis, tmp_path):
    result = CliRunner().invoke(
        cli, ["convert", str(negative_lis), "-o", str(tmp_path / "out")]
    )
    assert result.exit_code != 0
    assert "Success" not in result.output


def test_aq04_aqwa_parser_reads_full_coefficient_tables(tmp_path):
    rows = _lis_rows(60, lambda k: f"{1.0e6 * (k + 1):.4E}")
    lis = _write_lis(tmp_path / "long.LIS", rows, rows)
    result = AQWAParser().parse(lis)
    assert len(result.frequencies) == 60
    assert len(result.added_mass) == 60
    assert len(result.damping) == 60
    assert max(result.frequencies) == pytest.approx(0.1 + 0.02 * 59)


def test_aq04_aqwa_parser_rejects_unparsed_table_row(tmp_path):
    rows = _lis_rows(5, lambda k: f"{1.0e6:.4E}")
    bad = list(rows)
    bad[2] = bad[2].rsplit(" ", 1)[0] + " 1000000.0"  # last value not in E-format
    lis = _write_lis(tmp_path / "bad.LIS", bad, rows)
    with pytest.raises(ParserError):
        AQWAParser().parse(lis)


@pytest.mark.parametrize(
    "text",
    [
        "garbage header\nFREQUENCIES: 0.2 0.4 0.6\nno data here\n",
        "QTF DIFFERENCE FREQUENCY\nFREQUENCIES: 0.2 0.4\nDOF 1 HEADING 0 REAL 1 2 3 IMAG 0 0 0 0\n",
    ],
    ids=["no_block", "short_real_block"],
)
def test_aq06_qtf_parser_rejects_unparsed_qtf(tmp_path, text):
    f = tmp_path / "bad.qtf"
    f.write_text(text)
    with pytest.raises(ParserError):
        QTFParser().parse(f)


def test_aq07_orcaflex_qtf_export_rejects_missing_components(tmp_path):
    freqs = np.array([0.2, 0.4])
    comp = QTFComponent(
        dof=0,
        heading=0.0,
        qtf_type=QTFType.DIFFERENCE_FREQUENCY,
        frequencies_1=freqs,
        frequencies_2=freqs,
        amplitude=np.ones((2, 2)) * 5e5,
        phase=np.zeros((2, 2)),
    )
    qd = QTFData(
        qtf_type=QTFType.DIFFERENCE_FREQUENCY,
        components=[comp],
        frequencies=freqs,
        headings=np.array([0.0, 90.0]),
    )
    converter = OrcaFlexConverter(output_dir=tmp_path)
    converter.set_qtf_data(qd)
    try:
        path = converter._export_qtf(tmp_path, "v")
    except ConverterError:
        return
    rows = list(csv.reader(open(path, encoding="utf-8")))
    pytest.fail(f"missing QTF components exported as zeros: {rows[2]}")


def test_aq08_mean_drift_keeps_sign():
    freqs = np.array([0.2, 0.4])
    comp = QTFComponent(
        dof=0,
        heading=0.0,
        qtf_type=QTFType.DIFFERENCE_FREQUENCY,
        frequencies_1=freqs,
        frequencies_2=freqs,
        amplitude=np.array([[3e5, 0.0], [0.0, 4e5]]),
        phase=np.array([[np.pi, 0.0], [0.0, np.pi]]),
    )
    np.testing.assert_allclose(comp.get_mean_drift(), [-3e5, -4e5], rtol=1e-12)


def test_aq02_second_body_is_judged_on_its_own_unit_blocks():
    diagonal = [100.0] * 3 + [1e8] * 3 + [-100.0, 100, 100] + [1e8] * 3
    sets = _matrix_set([0.3], lambda w: np.diag(diagonal))
    report = CoefficientValidator().validate(
        NS(added_mass=sets, damping=sets, raos=None)
    )
    assert len([e for e in report.errors if "egative" in e]) == 2


def test_aq02_noise_within_the_same_unit_block_is_tolerated():
    sets = _matrix_set([0.3], lambda w: np.diag([-0.5, 100.0, 100, -1e5, 1e8, 1e8]))
    report = CoefficientValidator().validate(
        NS(added_mass=sets, damping=sets, raos=None)
    )
    assert report.errors == []
