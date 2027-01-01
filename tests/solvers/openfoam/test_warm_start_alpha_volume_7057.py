"""Warm-start A8 mapped alpha mass uses the shared relative_error operator (#7057).

Comparators are hand-derived values of |value - reference| / |reference|
(NIST DLMF 1.2.8, eq. 3.1.9). The 0.5 % limit is the module's own rule
(docs/domains/openfoam/warm_start.md, "mapped alpha mass") and is unchanged.
"""
from fractions import Fraction

import pytest

from digitalmodel.solvers.openfoam.warm_start.fields import (
    ALPHA_VOLUME_MATCH,
    alpha_volume_match,
    resharpen_alpha,
)

FIELD = "internalField nonuniform List<scalar>\n2\n(\n0.9\n0.1\n);\n"


def _field(tmp_path):
    path = tmp_path / "alpha.water"
    path.write_text(FIELD)
    return path


def test_criterion_records_operator_comparator_limit_and_source():
    record = ALPHA_VOLUME_MATCH.to_record()
    assert record["operator"] == "relative_error"
    assert record["comparator"] == "<="
    assert record["limit"] == {"value": "0.005", "unit": "1"}
    assert record["reference_floor"] is None
    assert "not from a standard" in record["source"]


def test_exact_edge_passes_where_binary_float_refused(tmp_path):
    # |0.603 - 0.6| / 0.6 = 0.003 / 0.6 = 1/200 exactly; binary float gave
    # 0.0050000000000000044 and the old local check refused it.
    path = _field(tmp_path)
    assert resharpen_alpha(path, 0.6, cell_volumes=[0.603, 0.5]) == 0.603
    result = alpha_volume_match(0.603, 0.6)
    assert result.status == "PASS"
    assert result.metric == Fraction(1, 200)
    text = path.read_text()
    assert "1.0\n0.0" in text  # resharpened at the 0.5 iso-surface


def test_excess_refuses_and_leaves_the_field_unchanged(tmp_path):
    # |202 - 200| / 200 = 0.01 > 0.005.
    path = _field(tmp_path)
    with pytest.raises(ValueError, match=r"A8 alpha mass differs by 1\.000% \(>0\.5%\)"):
        resharpen_alpha(path, 200.0, cell_volumes=[202.0, 7.0])
    assert path.read_text() == FIELD


def test_cell_count_default_is_kept(tmp_path):
    # Without cell volumes each wet cell counts 1: one wet cell against 1.
    path = _field(tmp_path)
    assert resharpen_alpha(path, 1.0) == 1.0


@pytest.mark.parametrize("expected", [0.0, float("nan"), float("inf")])
def test_zero_or_nonfinite_expected_volume_refuses(tmp_path, expected):
    # The old check passed a NaN expected volume (the comparison with NaN is
    # False) and a zero expected volume against a zero mapped volume (1e-12 floor).
    path = _field(tmp_path)
    with pytest.raises(ValueError, match="A8 alpha mass not evaluated"):
        resharpen_alpha(path, expected, cell_volumes=[0.0, 0.0])
    assert path.read_text() == FIELD
    assert alpha_volume_match(0.0, expected).status == "NOT_EVALUATED"


def test_nonfinite_cell_volume_refuses(tmp_path):
    path = _field(tmp_path)
    with pytest.raises(ValueError, match="A8 alpha mass not evaluated"):
        resharpen_alpha(path, 1.0, cell_volumes=[float("nan"), 1.0])
    assert path.read_text() == FIELD
