"""Peak load coefficients, DNV-RP-F109 (October 2010) Tables 3-9 and 3-10 (#7297).

Spot values were read from Tables 3-9 (C_Y*) and 3-10 (C_Z*) on page 18 of the
free DNV-RP-F109 October 2010 PDF (Sec. 3.6, Eqs. (3.40) and (3.41)).
"""

import json
import shutil
from pathlib import Path

import pytest

from digitalmodel.data_systems.engineering_databases import (
    CatalogueValidationError,
    load_f109_peak_load_coefficients,
)
from digitalmodel.subsea.on_bottom_stability.stability_cases import (
    DEFAULT_PEAK_COEFFICIENT_CATALOGUE,
    peak_load_coefficients_from_catalogue,
)

ROOT = Path(__file__).resolve().parents[3]
CATALOGUE = ROOT / "data" / "f109_peak_load_coefficients"
K_COLUMNS = [2.5, 5, 10, 20, 30, 40, 50, 60, 70, 100, 140]
M_ROWS = [0.0, 0.1, 0.2, 0.3, 0.4, 0.6, 0.8, 1.0, 2.0, 5.0, 10.0]
# (K*, M*): (C_Y*, C_Z*), read from Tables 3-9 and 3-10, page 18.
SPOT = {
    (2.5, 0.0): (13.0, 5.00),
    (10, 0.0): (4.55, 4.85),
    (140, 0.0): (1.30, 1.05),
    (20, 0.4): (1.78, 1.82),
    (5, 0.6): (3.30, 2.36),
    (30, 0.8): (1.44, 1.05),
    (60, 1.0): (1.20, 0.90),
    (2.5, 2.0): (1.52, 0.96),
    (40, 5.0): (1.01, 0.90),
    (100, 10.0): (1.00, 0.90),
}


def test_catalogue_is_the_default_and_holds_both_full_tables():
    assert DEFAULT_PEAK_COEFFICIENT_CATALOGUE == CATALOGUE
    tables = load_f109_peak_load_coefficients(CATALOGUE)
    assert set(tables) == {"C_Y", "C_Z"}
    assert tables["C_Y"]["table"] == "Table 3-9"
    assert tables["C_Z"]["table"] == "Table 3-10"
    for table in tables.values():
        assert table["k_star"] == K_COLUMNS
        assert table["m_star"] == M_ROWS
        assert len(table["values"]) == 11
        assert all(len(row) == 11 for row in table["values"])


@pytest.mark.parametrize(("k_star", "m_star"), sorted(SPOT))
def test_spot_values_match_tables_3_9_and_3_10(k_star, m_star):
    c_y, c_z = SPOT[(k_star, m_star)]
    found = peak_load_coefficients_from_catalogue(k_star, m_star)
    assert found["C_Y"] == pytest.approx(c_y, rel=0, abs=1e-12)
    assert found["C_Z"] == pytest.approx(c_z, rel=0, abs=1e-12)
    assert found["source"] == "DNV-RP-F109 (2010) Tables 3-9 and 3-10"
    assert found["method"] == "table entry"


def test_k_star_below_2_5_scales_c_y_and_holds_c_z_column():
    # Below Table 3-9: C_Y*(K*) = C_Y*(K* = 2.5) * 2.5 / K*; Table 3-10 heads its
    # first column K* <= 2.5.
    found = peak_load_coefficients_from_catalogue(1.25, 0.2)
    assert found["C_Y"] == pytest.approx(9.02 * 2.5 / 1.25, rel=1e-12)
    assert found["C_Z"] == pytest.approx(3.16, rel=0, abs=1e-12)


def test_k_star_above_140_uses_the_last_column():
    found = peak_load_coefficients_from_catalogue(400.0, 0.1)
    assert (found["C_Y"], found["C_Z"]) == (1.22, 0.97)


def test_off_grid_value_is_not_established_without_a_caller_rule():
    with pytest.raises(ValueError, match="not established"):
        peak_load_coefficients_from_catalogue(15.0, 0.3)


def test_linear_interpolation_is_opt_in_and_labelled():
    found = peak_load_coefficients_from_catalogue(15.0, 0.3, interpolation="linear")
    # Midway between K* = 10 and 20 on the M* = 0.3 row.
    assert found["C_Y"] == pytest.approx((2.79 + 2.01) / 2, rel=1e-12)
    assert found["C_Z"] == pytest.approx((3.53 + 2.14) / 2, rel=1e-12)
    assert "caller" in found["method"]
    found = peak_load_coefficients_from_catalogue(20, 0.5, interpolation="linear")
    assert found["C_Y"] == pytest.approx((1.78 + 1.71) / 2, rel=1e-12)


def test_m_star_above_10_is_not_established():
    with pytest.raises(ValueError, match="not established"):
        peak_load_coefficients_from_catalogue(10, 12.0, interpolation="linear")


@pytest.mark.parametrize(("k_star", "m_star"), [(0.0, 0.1), (-1.0, 0.1), (10, -0.1),
                                                (float("nan"), 0.1)])
def test_invalid_inputs_are_refused(k_star, m_star):
    with pytest.raises(ValueError):
        peak_load_coefficients_from_catalogue(k_star, m_star)


def test_loader_rejects_a_row_whose_table_disagrees(tmp_path):
    copy = tmp_path / "f109_peak_load_coefficients"
    shutil.copytree(CATALOGUE, copy)
    sources = (copy / "sources.yml").read_text(encoding="utf-8")
    (copy / "sources.yml").write_text(
        sources.replace('table: "Table 3-9"', 'table: "Table 3-8"'), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="table"):
        load_f109_peak_load_coefficients(copy)


def test_loader_rejects_a_missing_m_star_row(tmp_path):
    copy = tmp_path / "f109_peak_load_coefficients"
    shutil.copytree(CATALOGUE, copy)
    data = json.loads((copy / "data.json").read_text(encoding="utf-8"))
    del data["records"][3]
    (copy / "data.json").write_text(json.dumps(data), encoding="utf-8")
    with pytest.raises(CatalogueValidationError, match="M\\*"):
        load_f109_peak_load_coefficients(copy)
