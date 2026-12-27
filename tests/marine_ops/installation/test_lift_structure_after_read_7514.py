"""After-merge read of #7514: F07 spar-row centre of volume and input refusal.

1. The F07 suction anchor's centre of volume: OrcaFlex lists spar cylinders
   top first, so the 0.05 m solid cap (cylinder 1) is at the top of the
   stack, z = 29.95 to 30.00, not at the stack base. The check below is
   anchored on the source itself, not on the code's stacking rule: all four
   slings attach to the anchor at local z = 30, x or y = +-2.5, the rim of the
   OD 5 m cap (includes/11_links.yml), and both cap child buoys sit at
   z = 29.975, the cap's mid-height (includes/08_buoys.yml).
2. ``_spar_fields`` refuses invalid cylinder data instead of returning a
   wrong value or crashing with ZeroDivisionError.
3. ``_water_depth`` refuses a NaN, zero or negative depth, and a nonzero or
   malformed ``SeabedSlope`` whichever depth key is given.
"""

from __future__ import annotations

import copy
import datetime
import math
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation import lift_structure_cases as lsc
from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    expand_cases,
    extract_row,
    load_lift_structures,
)

ROOT = Path(__file__).resolve().parents[3]
F07 = ROOT / "docs/domains/orcaflex/examples/modular/F07/F07 Suction anchor lowering"
ANCHOR = "Suction anchor"

# Hand values (see the PR body):
# cap V_c = pi/4 * 5^2 * 0.05 = 0.981748 m3 at z = 29.975 (mid of 29.95 .. 30.00);
# walls V_w = pi/4 * (5^2 - 4.9^2) * 29.95 = 23.287448 m3 at z = 14.975 (mid of 0 .. 29.95);
# z_CoV = (0.981748 * 29.975 + 23.287448 * 14.975) / 24.269196 = 15.581786 m.
CAP = math.pi / 4 * 5.0**2 * 0.05
WALL = math.pi / 4 * (5.0**2 - 4.9**2) * 29.95
Z_COV = (CAP * 29.975 + WALL * 14.975) / (CAP + WALL)


def _buoy() -> dict:
    return copy.deepcopy(lsc._named(lsc._include(F07, "08_buoys.yml")["6DBuoys"], ANCHOR))


@pytest.fixture(scope="module")
def anchor():
    return next(r for r in load_lift_structures(DATABASE_DIR) if r["id"] == "orcina-f07-suction-anchor")


# --- 1. centre of volume -------------------------------------------------------

def test_hand_value():
    assert Z_COV == pytest.approx(15.581786297956347, abs=1e-12)
    assert 30.0 - Z_COV == pytest.approx(14.418213702043653, abs=1e-12)


def test_source_puts_the_cap_at_the_top():
    links = yaml.safe_load((F07 / "includes/11_links.yml").read_text(encoding="utf-8"))["Links"]
    ends = [end for link in links
            for end in link["Connection, ConnectionX, ConnectionY, ConnectionZ, ConnectionzRelativeTo"]
            if end[0] == ANCHOR]
    assert len(ends) == 4
    assert {float(end[3]) for end in ends} == {30.0}
    assert sorted(math.hypot(float(end[1]), float(end[2])) for end in ends) == [2.5] * 4
    buoy = _buoy()
    assert buoy["Cylinders"][0]["CylinderInnerDiameter"] == 0          # solid cap listed first
    assert float(buoy["Cylinders"][0]["CylinderLength"]) == 0.05
    buoys = lsc._include(F07, "08_buoys.yml")["6DBuoys"]
    children = [b for b in buoys if b["Connection"] == ANCHOR]
    assert {float(b["InitialPosition"][2]) for b in children} == {29.975}


def test_extracted_centre_of_volume_has_the_cap_at_the_top():
    row = extract_row(F07, ANCHOR)
    assert row["centre_of_volume_m"] == pytest.approx([0.0, 0.0, Z_COV], rel=1e-12)


def test_stored_centre_of_volume_has_the_cap_at_the_top(anchor):
    assert anchor["centre_of_volume_m"] == pytest.approx([0.0, 0.0, 15.581786297956347], rel=1e-12)
    # The cap is above the centre of volume, as the slings above it require.
    assert anchor["centre_of_volume_m"][2] > anchor["height_m"] / 2


def test_cases_carry_the_corrected_centre_of_volume(anchor):
    case = expand_cases([anchor], sea_states=[{"name": "source"}], lowering_depths_m=[0.0])[0]
    assert case["geometry"]["centre_of_volume_m"][2] == pytest.approx(Z_COV, rel=1e-12)


def test_cylinders_stay_in_source_order():
    fields = lsc._spar_fields(_buoy())
    assert fields["cylinders"][0]["inner_diameter_m"] == 0.0
    assert fields["cylinders"][0]["length_m"] == 0.05
    assert "top first" in lsc.__doc__


def test_single_cylinder_and_stack_base_offset():
    buoy = _buoy()
    buoy["Cylinders"] = buoy["Cylinders"][:1]
    assert lsc._spar_fields(buoy)["centre_of_volume_m"][2] == pytest.approx(0.025)
    buoy = _buoy()
    buoy["StackBaseCentre"] = [0, 0, 1]
    assert lsc._spar_fields(buoy)["centre_of_volume_m"][2] == pytest.approx(Z_COV + 1.0)


def test_two_cylinder_order():
    # Top: solid OD 2, L 1 (V = pi/4 * 4 = 3.141593); base: solid OD 1, L 3 (V = 2.356194).
    # z = (3.141593 * 3.5 + 2.356194 * 1.5) / 5.497787 = 2.642857 (= 37/14).
    buoy = _buoy()
    top, base = copy.deepcopy(buoy["Cylinders"][0]), copy.deepcopy(buoy["Cylinders"][0])
    top.update(CylinderOuterDiameter=2, CylinderInnerDiameter=0, CylinderLength=1)
    base.update(CylinderOuterDiameter=1, CylinderInnerDiameter=0, CylinderLength=3)
    buoy["Cylinders"] = [top, base]
    fields = lsc._spar_fields(buoy)
    assert fields["centre_of_volume_m"][2] == pytest.approx(37 / 14, rel=1e-12)
    assert fields["height_m"] == pytest.approx(4.0)


# --- 2. _spar_fields refuses invalid cylinder data ---------------------------------

BAD_SCALARS = [True, np.bool_(False), float("nan"), float("inf"), None, "5 m", "1:30",
               complex(5, 0), datetime.timedelta(seconds=5), datetime.datetime(2026, 1, 1),
               np.timedelta64(5, "s"), np.datetime64("2026-01-01"), np.ma.masked]


@pytest.mark.parametrize("key", ["CylinderOuterDiameter", "CylinderInnerDiameter", "CylinderLength",
                                 "CylinderAxialDragArea", "CylinderSlamForceDataEntry",
                                 "CylinderSlamForceDataExit"])
@pytest.mark.parametrize("value", BAD_SCALARS, ids=repr)
def test_bad_scalar_refused(key, value):
    buoy = _buoy()
    buoy["Cylinders"][1][key] = value
    with pytest.raises((TypeError, ValueError), match="cylinder 2"):
        lsc._spar_fields(buoy)


@pytest.mark.parametrize("key", ["DragForceCoefficient", "AddedMassForceCoefficient"])
@pytest.mark.parametrize("value", [[0.85, float("nan")], [0.85, None], [0.85, True], [0.85, -1.0],
                                   [0.85], None, "0.85", [0.85, np.timedelta64(1, "s")],
                                   [0.85, complex(1, 0)], np.ma.masked_array([0.85, 1.0], [0, 1])],
                         ids=repr)
def test_bad_coefficient_pair_refused(key, value):
    buoy = _buoy()
    buoy["Cylinders"][1][key] = value
    with pytest.raises((TypeError, ValueError), match="cylinder 2"):
        lsc._spar_fields(buoy)


@pytest.mark.parametrize("change", [
    {"CylinderInnerDiameter": 6},           # ID > OD: was V 15.323 m3, CoV 22.529 m
    {"CylinderLength": 0},                  # was accepted, height 29.05 m
    {"CylinderLength": -1},                 # was accepted, height 28.05 m
    {"CylinderOuterDiameter": -5},
    {"CylinderAxialDragArea": -1},
    {"CylinderSlamForceDataEntry": -1},
], ids=repr)
def test_out_of_domain_refused(change):
    buoy = _buoy()
    buoy["Cylinders"][1].update(change)
    with pytest.raises(ValueError, match="cylinder 2"):
        lsc._spar_fields(buoy)


@pytest.mark.parametrize("cylinders", [[], None, "x", [None]], ids=repr)
def test_empty_or_malformed_stack_refused(cylinders):
    buoy = _buoy()
    buoy["Cylinders"] = cylinders
    with pytest.raises((TypeError, ValueError)):
        lsc._spar_fields(buoy)


def test_zero_volume_refused():
    buoy = _buoy()
    for cyl in buoy["Cylinders"]:
        cyl["CylinderInnerDiameter"] = cyl["CylinderOuterDiameter"]
    with pytest.raises(ValueError, match="volume"):
        lsc._spar_fields(buoy)


def test_zero_axial_area_gives_cd_zero():
    buoy = _buoy()
    for cyl in buoy["Cylinders"]:
        cyl["CylinderAxialDragArea"] = 0
    fields = lsc._spar_fields(buoy)
    assert fields["drag_area_m2"][2] == 0.0
    assert fields["drag_coefficient"][2] == 0.0
    assert fields["drag_coefficient"][:2] == pytest.approx([0.85, 0.85])


@pytest.mark.parametrize("value", [[0, True, 0], [0, 0, float("nan")], [0, 0, None], None,
                                   [0, 0, np.timedelta64(1, "s")], [0, 0]], ids=repr)
def test_bad_stack_base_refused(value):
    buoy = _buoy()
    buoy["StackBaseCentre"] = value
    with pytest.raises((TypeError, ValueError)):
        lsc._spar_fields(buoy)


def test_numpy_integers_and_exponent_text_accepted():
    reference = lsc._spar_fields(_buoy())
    buoy = _buoy()
    for cyl in buoy["Cylinders"]:
        cyl["CylinderOuterDiameter"] = np.int64(5)
        cyl["CylinderLength"] = np.float32(cyl["CylinderLength"]) if cyl["CylinderLength"] == 1 \
            else cyl["CylinderLength"]
    buoy["Cylinders"][0]["CylinderAxialDragArea"] = "1963e-2"
    buoy["StackBaseCentre"] = [np.int32(0), np.int32(0), np.int32(0)]
    fields = lsc._spar_fields(buoy)
    assert fields["displaced_volume_m3"] == pytest.approx(reference["displaced_volume_m3"], rel=1e-12)
    assert fields["centre_of_volume_m"] == pytest.approx(reference["centre_of_volume_m"], rel=1e-12)
    assert fields["drag_coefficient"] == pytest.approx(reference["drag_coefficient"], rel=1e-12)
    assert type(fields["cylinders"][0]["outer_diameter_m"]) is float


# --- 3. _water_depth refuses NaN, zero and negative depths ---------------------------

@pytest.mark.parametrize("key", ["SeabedOriginDepth", "WaterDepth"])
@pytest.mark.parametrize("value", [float("nan"), 0, -5.0, float("inf"), None, True, np.bool_(True),
                                   "500 m", "8:20", complex(500, 0), datetime.timedelta(500),
                                   np.timedelta64(500, "s"), np.datetime64("2026-01-01"),
                                   np.ma.masked], ids=repr)
def test_bad_depth_refused(key, value):
    env = {"SeabedSlope": 0, key: value}
    with pytest.raises((TypeError, ValueError), match=key):
        lsc._water_depth(env)


@pytest.mark.parametrize("slope", [float("nan"), None, False, np.bool_(False), "0 deg",
                                   np.timedelta64(0, "s"), 1e-12], ids=repr)
@pytest.mark.parametrize("key", ["SeabedOriginDepth", "WaterDepth"])
def test_bad_or_sloped_seabed_refused(slope, key):
    with pytest.raises((TypeError, ValueError), match="SeabedSlope|level seabeds"):
        lsc._water_depth({"SeabedSlope": slope, key: 500})


@pytest.mark.parametrize("slope", [5, 5.0, np.int32(5), np.float64(-5.0)], ids=repr)
@pytest.mark.parametrize("key", ["SeabedOriginDepth", "WaterDepth"])
def test_nonzero_slope_refused_on_both_branches(slope, key):
    # A 5 deg slope over 100 m upslope changes the depth by 100 * tan(5 deg)
    # = 8.75 m, so a flat 100 m reading would be wrong.
    with pytest.raises(ValueError, match="level seabeds"):
        lsc._water_depth({key: 100, "SeabedSlope": slope})


@pytest.mark.parametrize("env", [{"SeabedOriginDepth": np.int64(500)},
                                 {"SeabedSlope": np.int64(0), "SeabedOriginDepth": "5e2"},
                                 {"WaterDepth": np.float32(500)},
                                 {"WaterDepth": np.int32(500), "SeabedSlope": 0.0}], ids=repr)
def test_good_depth_accepted(env):
    depth = lsc._water_depth(env)
    assert depth == 500.0 and type(depth) is float


def test_missing_depth_refused():
    with pytest.raises(KeyError, match="SeabedOriginDepth"):
        lsc._water_depth({})


def test_nan_depth_row_is_refused_downstream(anchor):
    row = dict(anchor, water_depth_m=float("nan"))
    with pytest.raises(ValueError):
        expand_cases([row], sea_states=[{"name": "source"}], lowering_depths_m=[50.0])
