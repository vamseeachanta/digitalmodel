"""Port headings (180-360 deg) mirror the starboard table with C_Y and C_M negated (#5974).

For a hull symmetric about its centreline, C_X(360 - h) = C_X(h),
C_Y(360 - h) = -C_Y(h) and C_M(360 - h) = -C_M(h). This is a closed-form
symmetry check that does not depend on the table values; the table below is
synthetic and linear in heading so interpolation is exact.
"""

import io

import numpy as np
import pandas as pd
import pytest

from digitalmodel.marine_ops.marine_engineering.environmental_loading.ocimf import (
    EnvironmentalConditions,
    EnvironmentalForces,
    OCIMFDatabase,
    VesselGeometry,
)

DISP = 100000.0


def _table(headings):
    rows = []
    for disp in (DISP, 2 * DISP):
        for h in headings:
            # Piecewise-linear, positive on the starboard side
            cy = h / 90.0 if h <= 90 else (180.0 - h) / 90.0
            rows.append(
                dict(
                    vessel_type="synthetic",
                    displacement=disp,
                    heading=float(h),
                    CXw=1.0 - h / 90.0,
                    CYw=0.5 * cy,
                    CMw=0.1 * cy,
                    CXc=0.8 - h / 112.5,
                    CYc=0.6 * cy,
                    CMc=0.2 * cy,
                )
            )
    buf = io.StringIO()
    pd.DataFrame(rows).to_csv(buf, index=False)
    buf.seek(0)
    return OCIMFDatabase(buf)


@pytest.fixture(scope="module")
def db():
    return _table(range(0, 181, 15))


@pytest.mark.parametrize(
    "port, stbd",
    [(315, 45), (270, 90), (-45, 45), (225, 135), (np.int32(315), 45),
     (np.float32(270.0), 90), (675, 45)],
)
def test_port_heading_negates_transverse_and_yaw(db, port, stbd):
    p = db.get_coefficients(port, DISP)
    s = db.get_coefficients(stbd, DISP)
    assert s.CYw > 0 and s.CYc > 0
    assert p.CXw == pytest.approx(s.CXw)
    assert p.CXc == pytest.approx(s.CXc)
    assert p.CYw == pytest.approx(-s.CYw)
    assert p.CMw == pytest.approx(-s.CMw)
    assert p.CYc == pytest.approx(-s.CYc)
    assert p.CMc == pytest.approx(-s.CMc)


@pytest.mark.parametrize("heading", [0, 180, 360, -180, 540])
def test_head_and_stern_unchanged(db, heading):
    c = db.get_coefficients(heading, DISP)
    ref = db.get_coefficients(heading % 360 if heading % 360 <= 180 else 0, DISP)
    assert c.CYw == pytest.approx(ref.CYw)
    assert c.CXw == pytest.approx(ref.CXw)


def test_issue_wind_case_port_bow_force_is_to_port(db):
    # Issue case ocimf-wind-315deg-port-bow: 30 m/s, A_L 5000 m2, rho_air 1.225,
    # C_Y(45) = 0.25 -> F_y(315) = -0.5 * 1.225 * 30**2 * 5000 * 0.25
    forces = EnvironmentalForces(db)
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    geom.lateral_area_wind = 5000.0
    cond = EnvironmentalConditions(wind_speed=30.0, wind_direction=315.0,
                                   current_speed=0.0, current_direction=315.0)
    _, fy, mz = forces.calculate_wind_forces(cond, geom, DISP)
    assert fy == pytest.approx(-0.5 * 1.225 * 30.0**2 * 5000.0 * 0.25)
    assert mz < 0


def test_opposite_wind_and_current_partly_cancel(db):
    forces = EnvironmentalForces(db)
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    stbd = forces.calculate_total_forces(
        EnvironmentalConditions(wind_speed=20.0, wind_direction=90.0,
                                current_speed=1.0, current_direction=90.0),
        geom, DISP)
    opposed = forces.calculate_total_forces(
        EnvironmentalConditions(wind_speed=20.0, wind_direction=90.0,
                                current_speed=1.0, current_direction=270.0),
        geom, DISP)
    assert opposed.current_fy == pytest.approx(-stbd.current_fy)
    assert opposed.total_fy == pytest.approx(stbd.wind_fy - stbd.current_fy)


def test_full_circle_table_is_not_folded():
    # A table that already covers 0-360 deg holds its own port data.
    db = _table(range(0, 181, 15))
    data = db.data.copy()
    port = data[(data.heading > 0) & (data.heading < 180)].copy()
    port["heading"] = 360.0 - port["heading"]
    for col in ("CYw", "CMw", "CYc", "CMc"):
        port[col] = -port[col] * 2.0  # deliberately not a mirror image
    buf = io.StringIO()
    pd.concat([data, port]).to_csv(buf, index=False)
    buf.seek(0)
    full = OCIMFDatabase(buf)
    assert full.get_coefficients(315, DISP).CYw == pytest.approx(-0.5)
    assert full.get_coefficients(45, DISP).CYw == pytest.approx(0.25)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), None, True, np.bool_(True),
                                 "", "45", 1 + 2j, np.timedelta64(5, "s"),
                                 np.array([45.0]), np.array([]), np.datetime64("2026-01-01")])
def test_bad_heading_is_refused_before_port_logic(db, bad):
    # #7849 refuses these headings; the port-heading logic never sees them.
    with pytest.raises(ValueError, match="heading"):
        db.get_coefficients(bad, DISP)


@pytest.mark.parametrize("bad", [float("nan"), float("inf"), 0.0, -1.0, None, False,
                                 np.bool_(False), "100000", np.timedelta64(5, "s")])
def test_bad_displacement_is_refused_at_a_port_heading(db, bad):
    with pytest.raises(ValueError, match="displacement"):
        db.get_coefficients(315.0, bad)


@pytest.mark.parametrize("heading", [np.int32(315), np.int64(315), np.float32(315.0), 315])
def test_numpy_integer_port_heading_mirrors(db, heading):
    c = db.get_coefficients(heading, np.int32(100000))
    assert (c.heading, c.table_heading) == pytest.approx((315.0, 45.0))
    assert c.CYw == pytest.approx(-db.get_coefficients(45, DISP).CYw)


# --- Second-reader round 1 -------------------------------------------------

def _db_from(frame):
    return OCIMFDatabase(io.StringIO(frame.to_csv(index=False)))


def test_identical_360_closure_row_still_mirrors_port_heading(db):
    # Point 1: a 360 row equal to the 0 row is a closure, not port data.
    data = db.data
    end = data[data.heading == 0].assign(heading=360.0)
    closed = _db_from(pd.concat([data, end]))
    c = closed.get_coefficients(315, DISP)
    assert (c.CXw, c.CYw, c.CMw, c.CXc, c.CYc, c.CMc) == pytest.approx(
        (0.5, -0.25, -0.05, 0.4, -0.3, -0.1))
    assert closed.get_coefficients(360, DISP).CXw == pytest.approx(1.0)


def test_closure_row_wind_load_matches_the_open_table(db):
    data = db.data
    end = data[data.heading == 0].assign(heading=360.0)
    closed = _db_from(pd.concat([data, end]))
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    geom.lateral_area_wind = 5000.0
    cond = EnvironmentalConditions(wind_speed=30.0, wind_direction=315.0,
                                   current_speed=0.0, current_direction=315.0)
    _, fy, mz = EnvironmentalForces(closed).calculate_wind_forces(cond, geom, DISP)
    # 551.25 Pa * 5000 m2 * -0.25 and 551.25 * 5000 * 300 * -0.05
    assert fy == pytest.approx(-689_062.5)
    assert mz == pytest.approx(-41_343_750.0)


def test_differing_360_row_without_port_data_is_rejected(db):
    data = db.data
    end = data[data.heading == 0].assign(heading=360.0, CYw=0.3)
    with pytest.raises(ValueError, match="360"):
        _db_from(pd.concat([data, end]))


def test_full_circle_table_with_closure_row_reads_port_data_directly(db):
    data = db.data
    port = data[(data.heading > 0) & (data.heading < 180)].copy()
    port["heading"] = 360.0 - port["heading"]
    for col in ("CYw", "CMw", "CYc", "CMc"):
        port[col] = -port[col] * 2.0
    end = data[data.heading == 0].assign(heading=360.0)
    full = _db_from(pd.concat([data, port, end]))
    assert full.get_coefficients(315, DISP).CYw == pytest.approx(-0.5)
    assert full.get_coefficients(315, DISP).table_heading == pytest.approx(315.0)


def test_missing_column_is_rejected(db):
    with pytest.raises(ValueError, match="CMc"):
        _db_from(db.data.drop(columns="CMc"))


@pytest.mark.parametrize("heading, wrapped, table", [
    (315, 315.0, 45.0), (-45, 315.0, 45.0), (675, 315.0, 45.0),
    (np.int32(270), 270.0, 90.0), (45, 45.0, 45.0), (360, 0.0, 0.0)])
def test_requested_heading_is_kept_apart_from_table_heading(db, heading, wrapped, table):
    # Point 2: heading is the wrapped request; table_heading is the lookup angle.
    c = db.get_coefficients(heading, DISP)
    assert c.heading == pytest.approx(wrapped)
    assert c.table_heading == pytest.approx(table)
    # Looking up the returned heading reproduces the same signed values.
    again = db.get_coefficients(c.heading, DISP)
    assert again.CYw == pytest.approx(c.CYw)
    assert again.CMc == pytest.approx(c.CMc)


def test_reported_coefficients_match_each_direction(db):
    # Point 2: wind at 90 deg, current at 270 deg.
    forces = EnvironmentalForces(db)
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    res = forces.calculate_total_forces(
        EnvironmentalConditions(wind_speed=20.0, wind_direction=90.0,
                                current_speed=1.0, current_direction=270.0),
        geom, DISP)
    assert (res.coefficients.CYw, res.coefficients.CMw) == pytest.approx((0.5, 0.1))
    cur = res.current_coefficients
    assert (cur.CYc, cur.CMc) == pytest.approx((-0.6, -0.2))
    # coefficients is the wind-heading lookup (#7849): its current fields are at 90 deg.
    assert res.coefficients.heading == pytest.approx(90.0)
    assert (res.coefficients.CYc, res.coefficients.CMc) == pytest.approx((0.6, 0.2))
    assert cur.heading == pytest.approx(270.0)
    assert cur.table_heading == pytest.approx(90.0)
    # Rebuild each load from the reported coefficient.
    q_w = 0.5 * 1.225 * 20.0**2          # 245 Pa
    q_c = 0.5 * 1025.0 * 1.0**2          # 512.5 Pa
    a_w, a_c, L = geom.lateral_area_wind, geom.lateral_area_current, geom.loa
    assert (a_w, a_c) == (3000.0, 4500.0)
    assert res.wind_fy == pytest.approx(q_w * a_w * res.coefficients.CYw)
    assert res.current_fy == pytest.approx(q_c * a_c * cur.CYc)
    assert res.current_fy == pytest.approx(-1_383_750.0)
    assert res.total_fy == pytest.approx(-1_016_250.0)
    assert res.current_mz == pytest.approx(q_c * a_c * L * cur.CMc)
    assert res.total_mz == pytest.approx(-116_325_000.0)


def test_reported_coefficients_same_side(db):
    forces = EnvironmentalForces(db)
    geom = VesselGeometry(loa=300.0, beam=50.0, draft=15.0)
    res = forces.calculate_total_forces(
        EnvironmentalConditions(wind_speed=20.0, wind_direction=90.0,
                                current_speed=1.0, current_direction=90.0),
        geom, DISP)
    cur = res.current_coefficients
    assert (cur.CYc, cur.CMc) == pytest.approx((0.6, 0.2))
    assert res.total_fy == pytest.approx(1_751_250.0)
    assert res.total_mz == pytest.approx(160_425_000.0)


# --- Second-reader round 2 -------------------------------------------------

def _closed_with_port_sample(data):
    end = data[data.heading == 0].assign(heading=360.0)
    port = data[(data.displacement == 2 * DISP) & (data.heading == 45)].assign(
        heading=315.0, CYw=-0.25, CMw=-0.05, CYc=-0.3, CMc=-0.1)
    return pd.concat([data, end, port])


def test_port_sample_at_one_displacement_is_rejected(db):
    # Point 1: one 315 deg row at 200,000 t would otherwise switch off
    # mirroring for 100,000 t, where 315 deg is bounded only by 180 and
    # 360 deg (zero sway), turning -689,062.5 N into 0 N without a warning.
    with pytest.raises(ValueError, match="mixed port coverage"):
        _db_from(_closed_with_port_sample(db.data))


def test_port_sample_at_one_displacement_rejected_with_numpy_ints(db):
    data = db.data.astype({"displacement": np.int32, "heading": np.int32})
    with pytest.raises(ValueError, match="mixed port coverage"):
        _db_from(_closed_with_port_sample(data))


def _full_port_rows(data):
    # Mirrored port rows 195-345 deg, with 315 deg set to CYw -0.3 so a direct
    # read (-0.3) differs from mirroring (-0.25).
    port = data[(data.heading > 0) & (data.heading < 180)].copy()
    port["heading"] = 360.0 - port["heading"]
    for col in ("CYw", "CMw", "CYc", "CMc"):
        port[col] = -port[col]
    port.loc[port.heading == 315.0, "CYw"] = -0.3
    return port


def test_port_samples_at_every_displacement_are_read_directly(db):
    data = db.data
    full = _db_from(pd.concat([data, _full_port_rows(data)]))
    assert full.has_port_data
    assert full.get_coefficients(315, DISP).CYw == pytest.approx(-0.3)
    assert full.get_coefficients(315, DISP).table_heading == pytest.approx(315.0)


@pytest.mark.parametrize("heading, cx", [
    (0, (1.0, 0.8)), (360, (1.0, 0.8)), (180, (-1.0, -0.8)),
    (-180, (-1.0, -0.8)), (540, (-1.0, -0.8))])
def test_head_and_stern_values_are_pinned(db, heading, cx):
    # Round-1 note: pin the endpoint values instead of comparing equivalent calls.
    c = db.get_coefficients(heading, DISP)
    assert (c.CXw, c.CXc) == pytest.approx(cx)
    assert (c.CYw, c.CMw, c.CYc, c.CMc) == pytest.approx((0.0, 0.0, 0.0, 0.0))


# --- Second-reader round 3 -------------------------------------------------

@pytest.mark.parametrize("blank", ["all", "100000"])
def test_blank_vessel_type_does_not_bypass_mixed_coverage(db, blank):
    # Point 2: a blank vessel_type was dropped by groupby, so the guard passed
    # and 315 deg at 100,000 t read CYw 0 instead of -0.25.
    data = _closed_with_port_sample(db.data)
    mask = slice(None) if blank == "all" else (data.displacement == DISP)
    data.loc[mask, "vessel_type"] = np.nan
    text = data.to_csv(index=False)
    assert ",100000.0,0.0," in text  # the field is really empty in the CSV
    with pytest.raises(ValueError, match="mixed port coverage"):
        OCIMFDatabase(io.StringIO(text))


def test_blank_vessel_type_with_full_port_coverage_reads_directly(db):
    data = db.data
    full = _db_from(pd.concat([data, _full_port_rows(data)]).assign(vessel_type=np.nan))
    assert full.has_port_data
    assert full.get_coefficients(315, DISP).CYw == pytest.approx(-0.3)


def _mirror_0_to_345(db):
    data = db.data
    port = data[(data.heading > 0) & (data.heading < 180)].copy()
    port["heading"] = 360.0 - port["heading"]
    for col in ("CYw", "CMw", "CYc", "CMc"):
        port[col] = -port[col]
    return _db_from(pd.concat([data, port]))


@pytest.mark.parametrize("heading", [352.5, np.int32(-8), np.float32(352.5)])
def test_full_table_without_360_row_closes_through_0(db, heading):
    # Point 3: a 0-345 table read 345-360 deg through the 0 row (360 = 0):
    # CXw = (0.833333 + 1) / 2 = 0.916667, CYw = (-0.083333 + 0) / 2 = -0.041667.
    full = _mirror_0_to_345(db)
    assert full.has_port_data
    assert 360.0 not in full.data.heading.to_numpy()  # caller's data unchanged
    import warnings as _w
    with _w.catch_warnings():
        _w.simplefilter("error")  # no "outside database range" warning
        c = full.get_coefficients(heading, DISP)
    h = float(heading) % 360
    frac = (h - 345.0) / 15.0
    assert c.CXw == pytest.approx(0.833333333 + frac * (1 - 0.833333333))
    assert c.CYw == pytest.approx(-0.083333333 * (1 - frac))
    assert c.table_heading == pytest.approx(h)


def test_full_table_without_360_row_wind_sway(db):
    # 30 m/s, 5,000 m2: q A = 0.5 x 1.225 x 30^2 x 5,000 = 2,756,250 N;
    # Fy = 2,756,250 x -0.041667 = -114,843.75 N (main before #5974: +114,843.75 N).
    full = _mirror_0_to_345(db)
    c = full.get_coefficients(352.5, DISP)
    assert 2756250.0 * c.CYw == pytest.approx(-114843.75)


# --- Second-reader round 4 (fix round 4) -----------------------------------

def test_table_to_195_is_rejected_as_partial_port_coverage():
    # Point 1: a 0-195 table read 270 deg across 195-360 deg (0 rows as 360):
    # CY(195) = 0.5 x (180 - 195)/90 = -0.083333, weight 90/165 towards 195,
    # CYw = -0.045455 instead of -0.5 (Fy 9 % of the right size, no warning).
    with pytest.raises(ValueError, match="partial port coverage"):
        _table(range(0, 196, 15))


def test_one_row_at_181_is_rejected_as_partial_port_coverage(db):
    data = db.data
    extra = data[data.heading == 180].assign(heading=181.0)
    with pytest.raises(ValueError, match="partial port coverage"):
        _db_from(pd.concat([data, extra]))


def test_lone_port_row_at_every_displacement_is_rejected(db):
    # The round-2 and round-3 direct-read tests used one 315 row: port set
    # {180, 315, 360} has a 135 deg gap against 15 deg starboard steps.
    data = db.data
    port = data[data.heading == 45].assign(
        heading=315.0, CYw=-0.25, CMw=-0.05, CYc=-0.3, CMc=-0.1)
    with pytest.raises(ValueError, match="partial port coverage"):
        _db_from(pd.concat([data, port]))


def test_lone_port_row_at_one_displacement_is_rejected(db):
    # r3 sparse-displacement case: full port rows at 200,000 t and one 315 row
    # (CYw -0.3) at 100,000 t. Before the fix 270 deg at 100,000 t read
    # between 180 (0) and 315 (-0.3): -0.3 x 90/135 = -0.2, against -0.5.
    data = db.data
    port = _full_port_rows(data)
    port = port[(port.displacement == 2 * DISP) | (port.heading == 315.0)]
    with pytest.raises(ValueError, match="partial port coverage"):
        _db_from(pd.concat([data, port]))


def test_mixed_coverage_message_is_checked_first(db):
    data = db.data
    port = data[(data.displacement == 2 * DISP) & (data.heading == 45)].assign(heading=315.0)
    with pytest.raises(ValueError, match="mixed port coverage"):
        _db_from(pd.concat([data, port]))


def test_full_port_coverage_with_int32_columns_reads_directly(db):
    data = pd.concat([db.data, _full_port_rows(db.data)])
    full = OCIMFDatabase.__new__(OCIMFDatabase)
    full.csv_path = None
    full.data = data.astype({"displacement": np.int32, "heading": np.int32})
    full._validate_data()
    full._setup_interpolators()
    assert full.has_port_data
    assert full.get_coefficients(np.int32(315), np.int32(DISP)).CYw == pytest.approx(-0.3)


@pytest.mark.parametrize("bad", [np.nan, np.inf, True, "abc", None])
def test_non_finite_or_non_numeric_heading_in_table_is_refused(db, bad):
    data = db.data.copy().astype({"heading": object})
    data.iloc[3, data.columns.get_loc("heading")] = bad
    obj = OCIMFDatabase.__new__(OCIMFDatabase)
    obj.csv_path = None
    obj.data = data
    with pytest.raises(ValueError, match="heading column must be finite"):
        obj._detect_port_data()


@pytest.mark.parametrize("bad", [np.nan, np.timedelta64(5, "s"), 1 + 2j])
def test_non_finite_or_non_real_displacement_in_table_is_refused(db, bad):
    data = db.data.copy().astype({"displacement": object})
    data.iloc[3, data.columns.get_loc("displacement")] = bad
    obj = OCIMFDatabase.__new__(OCIMFDatabase)
    obj.csv_path = None
    obj.data = data
    with pytest.raises(ValueError, match="displacement column must be finite"):
        obj._detect_port_data()


def test_fully_missing_heading_column_raises_naming_it(db):
    text = db.data.drop(columns="heading").to_csv(index=False)
    with pytest.raises(ValueError, match="heading"):
        OCIMFDatabase(io.StringIO(text))


# --- Second-reader round 9 note 1 (fix round 7) ----------------------------

@pytest.mark.parametrize("disp", [DISP, np.int32(DISP)])
def test_360_row_at_one_displacement_closes_the_others_through_0(db, disp):
    # A 0-345 table with a 360 row at 2 x DISP only: at DISP, 352.5 deg must
    # still read halfway from 345 to 0, CYw = (-0.083333 + 0) / 2 = -0.041667,
    # not the 345 value -0.083333.
    full = _mirror_0_to_345(db)
    data = full.data
    closure = data[(data.heading == 0) & (data.displacement == 2 * DISP)]
    part = _db_from(pd.concat([data, closure.assign(heading=360.0)]))
    import warnings as _w
    with _w.catch_warnings():
        _w.simplefilter("error")
        c = part.get_coefficients(352.5, disp)
    assert c.CYw == pytest.approx(-0.083333333 / 2)
    assert c.CXw == pytest.approx((0.833333333 + 1.0) / 2)
    assert part.get_coefficients(352.5, 2 * DISP).CYw == pytest.approx(-0.083333333 / 2)


def test_zero_d_array_heading_is_a_scalar(db):
    # Note 2: only arrays of one or more dimensions are refused.
    assert db.get_coefficients(np.array(315.0), DISP).CYw == pytest.approx(-0.25)


@pytest.mark.parametrize("bad", [np.nan, np.array([315.0]), np.timedelta64(315, "s"), True])
def test_bad_heading_refused_on_partly_closed_table(db, bad):
    full = _mirror_0_to_345(db)
    data = full.data
    closure = data[(data.heading == 0) & (data.displacement == 2 * DISP)]
    part = _db_from(pd.concat([data, closure.assign(heading=360.0)]))
    with pytest.raises(ValueError):
        part.get_coefficients(bad, DISP)
