"""GEF CPT reader in the package (#6964, from the #5774 pilot).

The column values below are those of the hand-written fixture
``tests/scripts/fixtures/pygef/synthetic_cpt.gef`` (not a site record):
penetration length m; qc, fs, u2 MPa; void qc -9999 at 0.08 m; net area
ratio 0.80 in ``#MEASUREMENTVAR= 3``.
"""

from pathlib import Path

import pytest

from digitalmodel.geotechnical.gef_cpt import GEFCPTError, cpt_from_gef_columns

FIXTURE = Path(__file__).resolve().parents[1] / "scripts" / "fixtures" / "pygef" / "synthetic_cpt.gef"

COLUMNS = {
    "penetrationLength": [0.00, 0.02, 0.04, 0.06, 0.08, 0.10],
    "coneResistance": [0.00, 0.50, 1.20, 2.40, -9999.0, 3.10],
    "localFriction": [0.000, 0.005, 0.012, 0.020, 0.025, 0.030],
    "porePressureU2": [0.000, 0.010, 0.015, 0.018, 0.021, 0.024],
}
UNITS = {"penetrationLength": "m", "coneResistance": "MPa", "localFriction": "MPa", "porePressureU2": "MPa"}
VOIDS = {"coneResistance": -9999.0}


def test_void_row_dropped_and_pressures_stored_in_pa():
    read = cpt_from_gef_columns(COLUMNS, units=UNITS, voids=VOIDS, file_area_ratio=0.80)
    cpt = read.cpt
    assert read.dropped_void_rows == (4,)
    assert cpt.depth_m == (0.00, 0.02, 0.04, 0.06, 0.10)
    assert 2.75e6 not in cpt.qc_pa  # pygef's default interpolation of the void
    row = cpt.depth_m.index(0.06)
    assert (cpt.qc_pa[row], cpt.fs_pa[row], cpt.u2_pa[row]) == pytest.approx((2.4e6, 20.0e3, 18.0e3))
    assert cpt.area_ratio == pytest.approx(0.80)
    assert read.area_ratio_source == "file cone_surface_quotient"


def test_no_area_ratio_in_file_or_call_is_refused():
    with pytest.raises(GEFCPTError, match="supply area_ratio"):
        cpt_from_gef_columns(COLUMNS, units=UNITS, voids=VOIDS)


def test_caller_area_ratio_used_when_file_has_none_and_conflict_refused():
    read = cpt_from_gef_columns(COLUMNS, units=UNITS, voids=VOIDS, area_ratio=0.75)
    assert read.cpt.area_ratio == pytest.approx(0.75)
    assert read.area_ratio_source == "caller"
    with pytest.raises(GEFCPTError, match="conflicts"):
        cpt_from_gef_columns(COLUMNS, units=UNITS, voids=VOIDS, file_area_ratio=0.80, area_ratio=0.70)


def test_void_u2_becomes_missing_not_zero():
    columns = dict(COLUMNS, porePressureU2=[0.0, 0.010, 0.015, -9999.0, 0.021, 0.024])
    read = cpt_from_gef_columns(
        columns, units=UNITS, voids={**VOIDS, "porePressureU2": -9999.0}, file_area_ratio=0.80
    )
    row = read.cpt.depth_m.index(0.06)
    assert read.cpt.u2_pa[row] is None
    assert read.cpt.qc_pa[row] == pytest.approx(2.4e6)


@pytest.mark.parametrize(
    "units, message",
    [
        ({**UNITS, "penetrationLength": "cm"}, "is not m"),
        ({**UNITS, "coneResistance": "bar"}, "coneResistance unit"),
        ({k: v for k, v in UNITS.items() if k != "localFriction"}, "no unit for localFriction"),
    ],
)
def test_unknown_or_missing_units_refused(units, message):
    with pytest.raises(GEFCPTError, match=message):
        cpt_from_gef_columns(COLUMNS, units=units, voids=VOIDS, file_area_ratio=0.80)


def test_missing_required_column_refused():
    columns = {k: v for k, v in COLUMNS.items() if k != "localFriction"}
    with pytest.raises(GEFCPTError, match="no localFriction column"):
        cpt_from_gef_columns(columns, units=UNITS, voids=VOIDS, file_area_ratio=0.80)


def test_nan_cell_is_dropped_as_void():
    columns = dict(COLUMNS, localFriction=[0.0, 0.005, float("nan"), 0.020, 0.025, 0.030])
    read = cpt_from_gef_columns(columns, units=UNITS, voids=VOIDS, file_area_ratio=0.80)
    assert read.dropped_void_rows == (2, 4)


def test_all_rows_void_refused():
    columns = dict(COLUMNS, coneResistance=[-9999.0] * 6)
    with pytest.raises(GEFCPTError, match="no row without a void"):
        cpt_from_gef_columns(columns, units=UNITS, voids=VOIDS, file_area_ratio=0.80)


def test_read_gef_cpt_reads_the_fixture():
    pytest.importorskip("pygef")
    from digitalmodel.geotechnical.gef_cpt import read_gef_cpt

    read = read_gef_cpt(FIXTURE)
    assert read.dropped_void_rows == (4,)
    assert read.cpt.qc_pa[read.cpt.depth_m.index(0.10)] == pytest.approx(3.1e6)
    assert read.cpt.area_ratio == pytest.approx(0.80)
