"""pygef CPT reader pilot (#5774).

Fixture ``fixtures/pygef/synthetic_cpt.gef`` is a hand-written GEF file (not a
site record): four columns (penetration length m; qc, fs, u2 MPa), net area
ratio 0.80, and a void qc (-9999) at 0.08 m. pygef's default would interpolate
that void to 2.75 MPa; the reader drops the row instead.
"""

import importlib.util
import sys
from pathlib import Path

import pytest

pytest.importorskip("pygef")

_HERE = Path(__file__).resolve().parent
_PILOT = _HERE.parents[1] / "scripts" / "oss_pilots" / "pygef_cpt_reader.py"
_spec = importlib.util.spec_from_file_location("pygef_cpt_reader", _PILOT)
pilot = importlib.util.module_from_spec(_spec)
sys.modules[_spec.name] = pilot  # dataclasses resolve the module by name
_spec.loader.exec_module(pilot)

GEF = _HERE / "fixtures" / "pygef" / "synthetic_cpt.gef"


def test_three_pinned_rows_in_si():
    read = pilot.read_cpt_file(GEF)
    cpt = read.cpt
    # Rows of the file: 0.02 m 0.50/0.005/0.010 MPa; 0.06 m 2.40/0.020/0.018;
    # 0.10 m 3.10/0.030/0.024. CPTData stores Pa.
    rows = {d: (q, f, u) for d, q, f, u in zip(cpt.depth_m, cpt.qc_pa, cpt.fs_pa, cpt.u2_pa)}
    assert rows[0.02] == pytest.approx((0.5e6, 5.0e3, 10.0e3))
    assert rows[0.06] == pytest.approx((2.4e6, 20.0e3, 18.0e3))
    assert rows[0.10] == pytest.approx((3.1e6, 30.0e3, 24.0e3))
    assert cpt.area_ratio == pytest.approx(0.80)
    assert read.area_ratio_source == "file cone_surface_quotient"


def test_void_qc_row_is_dropped_not_interpolated():
    read = pilot.read_cpt_file(GEF)
    assert read.dropped_void_rows == (4,)
    assert 0.08 not in read.cpt.depth_m
    assert 2.75e6 not in read.cpt.qc_pa


def _without_area_ratio(tmp_path):
    text = GEF.read_text().replace("#MEASUREMENTVAR= 3, 0.80, -, net area ratio\n", "")
    path = tmp_path / "no_ratio.gef"
    path.write_text(text)
    return path


def test_missing_area_ratio_is_refused_unless_supplied(tmp_path):
    path = _without_area_ratio(tmp_path)
    with pytest.raises(ValueError, match="supply area_ratio"):
        pilot.read_cpt_file(path)
    read = pilot.read_cpt_file(path, area_ratio=0.75)
    assert read.cpt.area_ratio == pytest.approx(0.75)
    assert read.area_ratio_source == "caller"


def test_conflicting_area_ratio_is_refused():
    with pytest.raises(ValueError, match="conflicts"):
        pilot.read_cpt_file(GEF, area_ratio=0.70)


def test_void_u2_becomes_unavailable(tmp_path):
    text = GEF.read_text().replace("0.06;2.40;0.020;0.018!", "0.06;2.40;0.020;-9999!")
    text = text.replace("#COLUMNVOID= 2, -9999.000000", "#COLUMNVOID= 2, -9999.000000\n#COLUMNVOID= 4, -9999.000000")
    path = tmp_path / "void_u2.gef"
    path.write_text(text)
    cpt = pilot.read_cpt_file(path).cpt
    assert cpt.u2_pa[cpt.depth_m.index(0.06)] is None
    assert cpt.qc_pa[cpt.depth_m.index(0.06)] == pytest.approx(2.4e6)
