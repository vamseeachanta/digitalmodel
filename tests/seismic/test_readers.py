from pathlib import Path

import numpy as np
import pytest

from digitalmodel.seismic.readers.ascii import read_ascii_accelerogram


FIXTURES = Path(__file__).parent / "fixtures"
G0_M_S2 = 9.80665


def test_reads_two_column_time_acceleration_and_converts_g_to_si():
    record = read_ascii_accelerogram(FIXTURES / "two_column_g.txt", units="g")

    assert record.npts == 4
    assert record.dt_s == pytest.approx(0.5)
    assert record.pga_g == pytest.approx(0.2)
    np.testing.assert_allclose(record.time_s, [0.0, 0.5, 1.0, 1.5])
    np.testing.assert_allclose(
        record.acceleration_m_s2,
        [0.0, 0.1 * G0_M_S2, -0.2 * G0_M_S2, 0.05 * G0_M_S2],
    )


def test_reads_single_column_dt_header_and_converts_cm_s2_to_si():
    record = read_ascii_accelerogram(
        FIXTURES / "single_column_dt_header.asc",
        units="cm_s2",
    )

    assert record.npts == 4
    assert record.dt_s == pytest.approx(0.25)
    np.testing.assert_allclose(record.time_s, [0.0, 0.25, 0.5, 0.75])
    np.testing.assert_allclose(record.acceleration_m_s2, [0.0, 0.1, -0.2, 0.05])


def test_rejects_nonuniform_two_column_time_step(tmp_path):
    path = tmp_path / "bad_dt.txt"
    path.write_text("0.0 0.0\n0.5 0.1\n1.2 0.2\n", encoding="utf-8")

    with pytest.raises(ValueError, match="uniform time step"):
        read_ascii_accelerogram(path, units="m_s2")


def test_requires_dt_for_single_column_without_header(tmp_path):
    path = tmp_path / "no_dt.asc"
    path.write_text("0.0\n1.0\n2.0\n", encoding="utf-8")

    with pytest.raises(ValueError, match="dt_s"):
        read_ascii_accelerogram(path, units="m_s2")


# Issue #6037: float() accepts "nan"/"inf", so non-finite samples must be
# refused explicitly (IEEE 754 NaN propagates into PGA and integration).
@pytest.mark.parametrize(
    ("text", "row"),
    [
        ("# dt: 0.02\n10\nnan\n-20\n", 2),
        ("# dt: 0.02\n10\n-20\nNaN\n", 3),
        ("# dt: 0.02\ninf\n10\n-20\n", 1),
        ("0.0 1.0\n0.5 -inf\n1.0 2.0\n", 2),
        ("0.0 1.0\nnan 2.0\n1.0 3.0\n", 2),
    ],
)
def test_rejects_non_finite_samples_naming_the_row(tmp_path, text, row):
    path = tmp_path / "non_finite.txt"
    path.write_text(text, encoding="utf-8")

    with pytest.raises(ValueError, match=rf"non-finite.*row {row}\b"):
        read_ascii_accelerogram(path, units="m_s2")


@pytest.mark.parametrize("dt", [float("nan"), float("inf"), 0.0, -0.02])
def test_rejects_non_finite_or_non_positive_dt(tmp_path, dt):
    path = tmp_path / "single.txt"
    path.write_text("10\n-20\n5\n", encoding="utf-8")

    with pytest.raises(ValueError):
        read_ascii_accelerogram(path, units="m_s2", dt_s=dt)


def test_rejects_non_finite_dt_header(tmp_path):
    path = tmp_path / "header_nan.txt"
    path.write_text("# dt: nan\n10\n-20\n5\n", encoding="utf-8")

    with pytest.raises(ValueError, match="dt_s"):
        read_ascii_accelerogram(path, units="m_s2")


def test_rejects_row_with_missing_acceleration_column(tmp_path):
    path = tmp_path / "missing_col.txt"
    path.write_text("0.0 1.0\n0.5\n1.0 2.0\n", encoding="utf-8")

    with pytest.raises(ValueError, match="one-column or two-column"):
        read_ascii_accelerogram(path, units="m_s2")


def test_accepts_numpy_integer_dt_and_keeps_finite_pga(tmp_path):
    path = tmp_path / "int_dt.txt"
    path.write_text("0.1\n0.2\n-0.3\n0\n", encoding="utf-8")

    record = read_ascii_accelerogram(path, units="g", dt_s=np.int32(1))

    assert record.dt_s == pytest.approx(1.0)
    assert record.pga_g == pytest.approx(0.3)
    np.testing.assert_allclose(record.time_s, [0.0, 1.0, 2.0, 3.0])
