"""OCIMF table coverage, heading convention and heading wrap (#7974).

Synthetic tables, linear in heading between samples (see
test_ocimf_port_heading_sign._table): C_Y,w = 0.5 * h / 90 for h <= 90 and
0.5 * (180 - h) / 90 above, negated on the port side.
"""

import io

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    OCIMFDatabase,
)

DISP = 100000.0


def _rows(headings, port=False):
    rows = []
    for disp in (DISP, 2 * DISP):
        for h in headings:
            s = 360.0 - h if port else h
            cy = s / 90.0 if s <= 90 else (180.0 - s) / 90.0
            sign = -1.0 if port else 1.0
            rows.append(dict(vessel_type="synthetic", displacement=disp,
                             heading=float(h), CXw=1.0 - s / 90.0,
                             CYw=sign * 0.5 * cy, CMw=sign * 0.1 * cy,
                             CXc=0.8 - s / 112.5, CYc=sign * 0.6 * cy,
                             CMc=sign * 0.2 * cy))
    return pd.DataFrame(rows)


def _db(frame):
    return OCIMFDatabase(io.StringIO(frame.to_csv(index=False)))


UNEVEN = [0, 15, 30, 45, 60, 180]


# --- Item 2: each port interval against its mirrored starboard interval ---

def test_uneven_table_with_one_270_row_is_rejected():
    # 270-360 mirrors 0-90, sampled every 15 deg on the starboard side: one
    # 90 deg port gap would read CYw(315) = -0.25 where starboard gives -0.354.
    frame = pd.concat([_rows(UNEVEN), _rows([270], port=True)])
    with pytest.raises(ValueError, match="mirrored starboard"):
        _db(frame)


def test_port_gap_as_wide_as_the_mirrored_starboard_step_loads():
    # 180-300 mirrors 60-180, one 120 deg starboard step: the gap is allowed.
    frame = pd.concat([_rows(UNEVEN), _rows([300, 315, 330, 345], port=True)])
    db = _db(frame)
    assert db.has_port_data
    assert db.get_coefficients(315, DISP).CYw == pytest.approx(-0.25)


def test_port_steps_built_from_decimal_increments_sit_on_the_limit():
    # 7.5 deg steps built as i * 7.5 on both sides: every gap equals its
    # mirrored starboard step and must count as on the limit.
    stbd = [i * 7.5 for i in range(25)]
    port = [360.0 - i * 7.5 for i in range(1, 24)]
    db = _db(pd.concat([_rows(stbd), _rows(port, port=True)]))
    assert db.get_coefficients(352.5, DISP).CYw == pytest.approx(-0.5 * 7.5 / 90)


def test_port_gap_one_step_too_wide_is_rejected():
    # 15 deg starboard steps, port missing 330: the 315-345 gap is 30 deg.
    port = [h for h in range(195, 360, 15) if h != 330]
    with pytest.raises(ValueError, match="mirrored starboard"):
        _db(pd.concat([_rows(range(0, 181, 15)), _rows(port, port=True)]))


# --- Item 4: headings outside 0-360 deg are refused ------------------------

def test_minus_180_to_180_table_is_rejected():
    frame = pd.concat([_rows(range(0, 181, 15)),
                       _rows(range(-165, 0, 15), port=True)])
    with pytest.raises(ValueError, match="0-360"):
        _db(frame)


@pytest.mark.parametrize("bad", [-1e-6, 360.001, 375.0, np.int32(-15)])
def test_heading_outside_0_360_is_rejected(bad):
    frame = _rows(range(0, 181, 15))
    frame.loc[frame.index[3], "heading"] = bad
    with pytest.raises(ValueError, match="0-360"):
        _db(frame)


# --- Item 5: the wrapped heading stays in [0, 360) -------------------------

@pytest.mark.parametrize("tiny", [-1e-20, np.float32(-1e-30), -0.0])
def test_tiny_negative_heading_wraps_to_0(tiny):
    c = _db(_rows(range(0, 181, 15))).get_coefficients(tiny, DISP)
    assert c.heading == 0.0
    assert c.CXw == pytest.approx(1.0)


def test_heading_360_wraps_to_0():
    assert _db(_rows(range(0, 181, 15))).get_coefficients(360.0, DISP).heading == 0.0


# --- Comment 1: 360 rows stand in for missing 0 rows ----------------------

def test_port_table_with_360_rows_and_no_0_rows_reads_the_360_row():
    stbd = _rows(range(15, 181, 15))
    port = _rows(range(195, 361, 15), port=True)
    port.loc[port.heading == 360.0, "CXw"] = 1.0
    db = _db(pd.concat([stbd, port]))
    import warnings
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        c = db.get_coefficients(0.0, DISP)
        mid = db.get_coefficients(7.5, DISP)
    assert c.CXw == pytest.approx(1.0)
    assert c.table_heading == 0.0
    assert mid.CYw == pytest.approx(0.5 * 7.5 / 90)


# --- Comment 4: the partial-closure message names its cause ---------------

def test_half_table_with_360_row_at_one_displacement_names_partial_closure():
    half = _rows(range(0, 181, 15))
    end = half[(half.heading == 0) & (half.displacement == DISP)]
    with pytest.raises(ValueError, match="only at some displacements"):
        _db(pd.concat([half, end.assign(heading=360.0)]))


def test_port_edge_built_from_decimal_steps_counts_as_on_the_starboard_edge():
    # 300 built as 20 * 0.3 * 50 with 0.3 = 0.1 + 0.2 (300.00000000000006):
    # its mirror edge 60 must not pull in the 45-60 starboard step.
    edge = 20 * (0.1 + 0.2) * 50
    assert edge != 300.0
    frame = pd.concat([_rows(UNEVEN), _rows([edge, 315, 330, 345], port=True)])
    assert _db(frame).has_port_data



def test_table_360_row_built_from_decimals_counts_as_360():
    # 360.00000000000006 is 360 deg with rounding error, not a heading
    # outside 0-360 deg; it is read as the 360 row.
    end = 360.0 + 6e-14
    assert end != 360.0
    frame = pd.concat([_rows(range(0, 181, 15)),
                       _rows(range(195, 360, 15), port=True),
                       _rows([end], port=True)])
    db = _db(frame)
    assert db.headings.max() == 360.0
    assert db.get_coefficients(352.5, DISP).CYw == pytest.approx(-0.5 * 7.5 / 90)


def test_table_0_row_at_minus_1e_12_counts_as_0():
    import warnings
    db = _db(_rows([-1e-12] + list(range(15, 181, 15))))
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        assert db.get_coefficients(0.0, DISP).CXw == pytest.approx(1.0)
