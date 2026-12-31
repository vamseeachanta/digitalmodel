# Copyright (c) 2024 Digital Model Project
# Licensed under the MIT License. See LICENSE file for details.
"""KCS Holtrop inputs at the Case 2.1 running attitude (#7715 sinkage/trim item).

Comparators:
- level attitude: the even-keel inputs of ``kcs_holtrop_inputs`` exactly;
- pure sinkage: the grid integrators at the raised waterline Z = -sigma, and
  the waterplane estimate dV = AWP * |sigma| by hand;
- pure trim: TF - TA = Lpp sin(tau) and T = T0 cos(tau) by hand;
- the six (Fr, CT, sinkage, trim) rows of ``kcs_resistance_efd.yaml`` row
  ``kcs_t2015_case_2_1_free_with_rudder``, read here independently;
- full-scale sinkage = model sinkage x 230 / 7.2786 (Froude scaling).
The attitude CT values are derived values of this method (pinned, not
validation).
"""

import datetime
import math
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml

FIXTURE = (Path(__file__).resolve().parents[1] / "fixtures" / "test_vectors" /
           "marine" / "kcs_resistance_efd.yaml")
T0 = 10.80034          # grid keel depth below the design waterline [m]
SCALE = 230.0 / 7.2786


def _rows():
    data = yaml.safe_load(FIXTURE.read_text(encoding="utf-8"))
    (row,) = [r for r in data["reference_rows"]
              if r["id"] == "kcs_t2015_case_2_1_free_with_rudder"]
    return row["series"]["points"]


@pytest.fixture(scope="module")
def ra():
    from digitalmodel.naval_architecture import kcs_running_attitude as mod
    return mod


@pytest.fixture(scope="module")
def comparison(ra):
    return ra.kcs_attitude_comparison()


def test_level_attitude_reproduces_the_even_keel_inputs(ra):
    from digitalmodel.naval_architecture.kcs_holtrop_inputs import kcs_holtrop_inputs
    level = ra.kcs_holtrop_inputs_at_attitude(0.0, 0.0)["hull_inputs"]
    assert level == kcs_holtrop_inputs()["hull_inputs"]


def test_pure_sinkage_is_the_raised_waterline(ra):
    from digitalmodel.naval_architecture import kcs_holtrop_inputs as ki
    tris = ra._hull()[0]
    sunk = ra.kcs_holtrop_inputs_at_attitude(-0.5, 0.0)
    h = sunk["hull_inputs"]
    vol = ki.volume_and_lcb(tris, 0.5)["volume_m3"]
    wp = ki.waterplane(tris, 0.5)
    assert h["displacement_volume_m3"] == pytest.approx(vol, rel=1e-12)
    assert h["waterplane_coefficient"] == pytest.approx(
        wp["area_m2"] / (wp["length_m"] * wp["beam_m"]), rel=1e-12)
    assert h["draft_m"] == h["draft_forward_m"] == pytest.approx(T0 + 0.5, rel=1e-15)
    # By hand: AWP = 0.82205 x 232.466 x 32.2 = 6153 m^2, so 0.5 m of parallel
    # sinkage adds about 3077 m^3 to the 52035 m^3 at rest (flare adds a little).
    dv = h["displacement_volume_m3"] - 52035.44
    assert 3077.0 < dv < 3077.0 * 1.02


def test_pure_trim_drafts_are_the_rotation_by_hand(ra):
    from digitalmodel.naval_architecture import kcs_holtrop_inputs as ki
    tau = math.radians(-0.169)
    h = ra.kcs_holtrop_inputs_at_attitude(0.0, -0.169)
    ta = h["attitude"]["draft_aft_m"]
    tf = h["hull_inputs"]["draft_forward_m"]
    # Bow down: TF - TA = 230 sin(0.169 deg) = 230 x 0.00294961 = 0.678409 m.
    assert tf - ta == pytest.approx(0.678409, abs=1e-6)
    assert tf - ta == pytest.approx(-230.0 * math.sin(tau), rel=1e-12)
    assert h["hull_inputs"]["draft_m"] == pytest.approx(T0 * math.cos(tau), rel=1e-15)
    # Bow down moves the centre of buoyancy forward (X runs aft).
    level_x = ki.volume_and_lcb(ra._hull()[0])["centroid_x_m"]
    assert h["attitude"]["lcb_x_m"] < level_x


def test_points_carry_the_case_2_1_attitudes(comparison):
    rows = _rows()
    pts = comparison["points"]
    assert len(pts) == len(rows) == 6
    for p, r in zip(pts, rows):          # first, last and every point
        assert p["froude_lpp"] == r["froude"]
        assert p["ct_efd"] == r["ct"]
        assert p["sinkage_cm"] == r["sinkage_cm"]
        assert p["trim_deg"] == r["trim_deg"]
        sigma = r["sinkage_cm"] / 100.0 * SCALE
        assert p["sinkage_full_scale_m"] == pytest.approx(sigma, rel=1e-12)
        tau = math.radians(r["trim_deg"])
        assert p["draft_m"] == pytest.approx(T0 * math.cos(tau) - sigma, rel=1e-12)
    # Fr 0.260 by hand: -1.394 cm x 31.5995 = -0.44050 m, so
    # T = 10.80034 cos(0.169 deg) + 0.44050 = 10.80029 + 0.44050 = 11.24079 m.
    assert pts[4]["sinkage_full_scale_m"] == pytest.approx(-0.44050, abs=1e-5)
    assert pts[4]["draft_m"] == pytest.approx(11.24079, abs=1e-5)


def test_even_keel_column_is_the_tank_comparison(comparison):
    from digitalmodel.naval_architecture.kcs_tank_comparison import kcs_tank_comparison
    bare = kcs_tank_comparison(cstern_values=(0,))["cases"][0]["points"]
    for p, b in zip(comparison["points"], bare):
        assert p["ct_even_keel"] == b["ct_holtrop"]
        assert p["percent_difference_even_keel"] == b["percent_difference"]
    assert comparison["points"][4]["percent_difference_even_keel"] == pytest.approx(
        5.968367, abs=1e-6)


def test_attitude_percentage_difference_and_pinned_values(comparison):
    for p in comparison["points"]:
        assert p["percent_difference"] == pytest.approx(
            100.0 * (p["ct_holtrop"] - p["ct_efd"]) / p["ct_efd"], rel=1e-12)
    # Derived values of this method, Cstern 0 (pinned, not validation).
    got = [round(p["percent_difference"], 6) for p in comparison["points"]]
    assert got == pytest.approx(PINNED_ATTITUDE, abs=1e-6)


PINNED_ATTITUDE = [-0.562733, -1.484936, 3.227175, 8.283103, 8.579307, -0.40056]


def test_gaps_name_the_attitude_basis(comparison):
    text = " ".join(comparison["not_established"])
    assert "attitude basis" in text
    assert "even-keel design waterline" not in text


BAD = [True, np.bool_(False), None, "0.1", float("nan"), float("inf"),
       complex(0.1, 0.0), datetime.timedelta(seconds=1),
       datetime.datetime(2026, 1, 1), np.ma.masked, b"0"]


@pytest.mark.parametrize("bad", BAD)
@pytest.mark.parametrize("name", ["sinkage_m", "trim_deg"])
def test_attitude_refuses_bad_values(ra, name, bad):
    kwargs = {"sinkage_m": 0.0, "trim_deg": 0.0, name: bad}
    with pytest.raises((TypeError, ValueError), match=rf"\b{name} must"):
        ra.kcs_holtrop_inputs_at_attitude(**kwargs)


@pytest.mark.parametrize("bad", BAD)
def test_comparison_refuses_bad_cstern(ra, bad):
    with pytest.raises((TypeError, ValueError), match=r"\bcstern must"):
        ra.kcs_attitude_comparison(cstern=bad)


def test_numpy_and_decimal_inputs_are_accepted(ra):
    a = ra.kcs_holtrop_inputs_at_attitude(np.int32(0), np.float32(0.0))
    b = ra.kcs_holtrop_inputs_at_attitude(Decimal("0"), 0)
    assert a["hull_inputs"] == b["hull_inputs"]


@pytest.mark.parametrize("sinkage", [10.80034, 10.80034 * (1 - 1e-12),
                                     -4.20003, -(0.1 * 42.0003)])
def test_waterline_on_the_keel_or_the_lid_is_refused(ra, sinkage):
    # Lifted by T0 the waterline sits on the keel; sunk by the 4.20003 m
    # freeboard of the grid it sits on the lid. Both count as on the edge.
    with pytest.raises(ValueError, match="waterline"):
        ra.kcs_holtrop_inputs_at_attitude(sinkage, 0.0)


def test_waterline_just_inside_is_accepted(ra):
    h = ra.kcs_holtrop_inputs_at_attitude(-4.2, 0.0)["hull_inputs"]
    assert h["draft_m"] == pytest.approx(T0 + 4.2, rel=1e-15)


@pytest.mark.parametrize("trim", [90.0, -90.0, 9.0, -9.0])
def test_trim_that_lifts_an_end_clear_is_refused(ra, trim):
    with pytest.raises(ValueError, match="trim_deg|waterline"):
        ra.kcs_holtrop_inputs_at_attitude(0.0, trim)


@pytest.mark.parametrize("edge", [-10, 10, 0.1 * 100, -(0.1 * 100)])
def test_cstern_on_the_h82_range_edge_is_accepted(ra, edge):
    out = ra.kcs_attitude_comparison(cstern=edge)
    assert out["stern_shape_cstern"] in (-10.0, 10.0)


@pytest.mark.parametrize("bad", [10.5, -10.5])
def test_cstern_outside_the_range_is_refused(ra, bad):
    with pytest.raises(ValueError, match=r"\bcstern must"):
        ra.kcs_attitude_comparison(cstern=bad)
