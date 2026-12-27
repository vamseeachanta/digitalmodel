"""Revision D of the wind_propulsion module report (#7994): source re-read.

The Appendix 2 matrix CSV is compared cell by cell with an independent parse
of MEPC.1/Circ.896 Table 1. The stored re-read record names the PDF by
SHA-256 and binds the CSV by SHA-256, so a later edit of the CSV makes the
record stale. Finding F2 (basis of the stowage limit) and the open top bin
are recorded in ``REFERENCES`` with their locators.
"""
import hashlib
import importlib.util
import json
from pathlib import Path

import pytest

from digitalmodel.wind_propulsion.performance import load_circ896_wind_matrix
from digitalmodel.wind_propulsion.sources import REFERENCES

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "src/digitalmodel/wind_propulsion/data"
CSV = DATA / "imo_circ896_global_wind_matrix.csv"
RECORD = DATA / "circ896_matrix_reread.json"
SCRIPT = ROOT / "scripts/wind_propulsion/reread_circ896_matrix.py"


def _script():
    spec = importlib.util.spec_from_file_location("reread_circ896_matrix", SCRIPT)
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


SNIPPET = """
                                    GLOBAL WIND PROBABILITY MATRIX Wk
         Wind Angle [°]
                            0      5     10
Wind Speed [m/s]
         <1               0.0001 0.0002 0.0003
        >=25              0.0000 0.0000 0.0004

         Wind Angle [°]
                           15     20     25
Wind Speed [m/s]
         <1               0.0005 0.0006 0.0007
        >=25              0.0000 0.0000 0.0008
"""


def test_parser_reads_every_block_of_the_layout_text():
    cells = _script().parse_table1(SNIPPET)
    assert cells == {
        ("<1", 0): "0.0001", ("<1", 5): "0.0002", ("<1", 10): "0.0003",
        ("<1", 15): "0.0005", ("<1", 20): "0.0006", ("<1", 25): "0.0007",
        (">=25", 0): "0.0000", (">=25", 5): "0.0000", (">=25", 10): "0.0004",
        (">=25", 15): "0.0000", (">=25", 20): "0.0000", (">=25", 25): "0.0008",
    }


def test_parser_refuses_a_row_with_a_missing_value():
    bad = SNIPPET.replace("0.0001 0.0002 0.0003", "0.0001 0.0002")
    with pytest.raises(ValueError):
        _script().parse_table1(bad)


def test_compare_reports_a_changed_cell():
    mod = _script()
    pdf = mod.parse_table1(SNIPPET)
    csv_cells = dict(pdf)
    csv_cells[("<1", 5)] = "0.0009"
    assert mod.compare(csv_cells, pdf) == [{"speed_bin": "<1", "angle_deg": 5,
                                            "csv": "0.0009", "pdf": "0.0002"}]


def test_reread_record_binds_the_committed_csv():
    record = json.loads(RECORD.read_text(encoding="utf-8"))
    assert record["csv_sha256"] == hashlib.sha256(CSV.read_bytes()).hexdigest()
    assert record["pdf_sha256"] == (
        "bed74335af8029b1c92537f5fd643f119e3c4997e8f95032f4a51f772754f6b6")
    assert record["cells_compared"] == 26 * 72
    assert record["differences"] == []
    assert record["printed_sum"] == "0.9960"


def test_csv_cells_rebuild_the_record_comparison():
    mod = _script()
    cells = mod.read_csv_cells(CSV)
    assert len(cells) == 26 * 72
    assert round(sum(float(v) for v in cells.values()), 4) == 0.996


def test_open_top_bin_is_zero_so_its_centre_does_not_change_power():
    top = [c for c in load_circ896_wind_matrix() if c.tws10_mps == 25.5]
    assert len(top) == 72
    assert all(c.probability == 0.0 for c in top)
    ref = REFERENCES["open_top_bin_centre_25p5"]
    assert ref.status == "to verify"
    assert "2.4.3.1.2" in ref.locator
    assert "power is unchanged but q can vary" in ref.note


def test_f2_operational_domain_basis_is_recorded():
    ref = REFERENCES["operational_domain_basis"]
    assert ref.status == "confirmed"
    assert "2.4.4.2" in ref.locator and "Annex page 16" in ref.locator
    assert "operations manual" in ref.note


@pytest.mark.parametrize("defect", ["lower", "upper", "missing_column", "duplicate", "missing", "top"])
def test_csv_speed_bins_must_match_the_printed_intervals(tmp_path, defect):
    rows = CSV.read_text(encoding="utf-8").splitlines()
    if defect == "lower":
        rows[6] = rows[6].replace("<6,5,6,", "<6,6,6,")
    elif defect == "upper":
        rows[6] = rows[6].replace("<6,5,6,", "<6,5,7,")
    elif defect == "missing_column":
        rows = [",".join(row.split(",")[:1] + row.split(",")[2:]) for row in rows]
    elif defect == "duplicate":
        rows.append(rows[6])
    elif defect == "missing":
        del rows[6]
    else:
        rows[-1] = rows[-1].replace(">=25,25,,", ">=25,25,26,")
    path = tmp_path / "matrix.csv"
    path.write_text("\n".join(rows), encoding="utf-8")
    with pytest.raises(ValueError, match="speed bin"):
        _script().read_csv_cells(path)
