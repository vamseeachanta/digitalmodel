"""C.3 lumped-body rows from synthetic snapshots (issue 2153).

Fixture numbers are chosen mathematical inputs, not design values. Equations:
Orcina, "Morison's equation" (online help, retrieved 2026-12-24): added mass
Ca*Delta with Delta = rho*V the displaced fluid mass; drag factor rho*Cd*A/2.
"""

import datetime
import json
import math

import numpy as np
import pytest

from digitalmodel.drilling_riser.model_appendix_lumped import LumpedBodySnapshot
from digitalmodel.drilling_riser.model_data_appendix import build_appendix
from tests.drilling_riser.test_model_data_appendix import (
    DIGEST, MODEL_BYTES, component)


def body(name="buoy", elevation=7.5, **changes):
    fields = dict(mass_kg=100.0, displaced_volume_m3=2.0,
                  ca={"x": 1.5}, added_mass_kg={"y": 10.0},
                  cd={"x": 1.2}, drag_area_m2={"x": 0.5},
                  cog_m=(0.0, 0.0, -0.1), cob_m=(0.0, 0.0, 0.2))
    fields.update(changes)
    return LumpedBodySnapshot(name, elevation, DIGEST, "synthetic input", **fields)


def lumped(*bodies, components=None):
    # Line spans 10 m (top of "upper") to 0 m (bottom of "lower"); density 8.
    parts = components or (component(), component("lower", 5, 0))
    result = build_appendix(MODEL_BYTES, parts, water_density_kg_m3=8.0,
                            water_density_source="synthetic density input",
                            lumped_bodies=bodies)
    return result, result["tables"]["C.3"]["lumped_bodies"]


def test_lumped_added_mass_and_drag_are_hand_checked():
    result, table = lumped(body())
    row = table["rows"][0]
    assert DIGEST in table["caption"]
    assert row["displaced_mass_kg"] == 16.0           # rho*V = 8*2
    x, y, z = (row["directions"][k] for k in "xyz")
    assert x["added_mass_kg"] == 24.0                 # Ca*rho*V = 1.5*16
    assert x["added_mass_status"] == "CALCULATED"
    assert x["total_inertial_mass_kg"] == 124.0       # 100 + 24
    assert math.isclose(x["cd_area_m2"], 0.6, rel_tol=1e-12)          # 1.2*0.5
    assert math.isclose(x["drag_factor_kg_m"], 2.4, rel_tol=1e-12)    # 8*0.6/2
    assert y["added_mass_kg"] == 10.0 and y["added_mass_status"] == "SUPPLIED"
    assert y["total_inertial_mass_kg"] == 110.0
    assert z["added_mass_kg"] is None and z["added_mass_status"] == "NOT_EVALUATED"
    assert y["drag_factor_kg_m"] is None and y["drag_status"] == "NOT_EVALUATED"
    assert row["cog_m"] == [0.0, 0.0, -0.1] and row["cob_m"] == [0.0, 0.0, 0.2]
    assert json.loads(json.dumps(result, allow_nan=False)) == result
    assert "Lumped bodies (C.3)" not in " ".join(result["not_evaluated"])


def test_omitted_bodies_leave_c3_unchanged():
    result = build_appendix(MODEL_BYTES, [component()], water_density_kg_m3=8.0,
                            water_density_source="synthetic density input")
    assert "lumped_bodies" not in result["tables"]["C.3"]
    assert "Lumped bodies (C.3)" in result["not_evaluated"]


def test_bodies_sorted_top_down_and_numpy_ints_accepted():
    _, table = lumped(body("low", 1.0), body("high", np.int32(9),
                                             mass_kg=np.int32(100)))
    assert [r["body_id"] for r in table["rows"]] == ["high", "low"]
    assert table["rows"][0]["directions"]["x"]["total_inertial_mass_kg"] == 124.0


@pytest.mark.parametrize("elevation", [10.0, 0.0, 0.3 - 0.1 * 3, 10 * (0.1 * 3) / 0.3])
def test_elevation_on_line_end_counts_as_on_line(elevation):
    _, table = lumped(body(elevation=elevation))
    assert table["rows"][0]["elevation_m"] == elevation


@pytest.mark.parametrize("elevation", [10.001, -0.001])
def test_elevation_outside_line_is_refused(elevation):
    with pytest.raises(ValueError, match="elevation"):
        lumped(body(elevation=elevation))


BAD = [True, np.bool_(True), np.ma.masked, math.nan, None, 1 + 2j, "1.0",
       datetime.timedelta(1), datetime.datetime(2026, 1, 1)]


@pytest.mark.parametrize("value", BAD + [-1.0])
@pytest.mark.parametrize("field", ["mass_kg", "displaced_volume_m3"])
def test_bad_scalars_refused(field, value):
    with pytest.raises((TypeError, ValueError)):
        lumped(body(**{field: value}))


@pytest.mark.parametrize("value", [v for v in BAD if v is not None] + [-1.0])
@pytest.mark.parametrize("field", ["ca", "added_mass_kg", "cd", "drag_area_m2"])
def test_bad_direction_values_refused(field, value):
    with pytest.raises((TypeError, ValueError)):
        lumped(body(**{field: {"z": value}}))


@pytest.mark.parametrize("value", BAD)
def test_bad_elevation_and_position_refused(value):
    with pytest.raises((TypeError, ValueError)):
        lumped(body(elevation=value))
    with pytest.raises((TypeError, ValueError)):
        lumped(body(cog_m=(0.0, value, 0.0)))


@pytest.mark.parametrize("changes", [
    {"ca": {"y": 1.0}},                    # y has both Ca and added mass
    {"cd": {"w": 1.0}},                    # unknown direction
    {"cob_m": (0.0, 0.0)},                 # not three coordinates
    {"cog_m": "000"},
])
def test_ambiguous_or_malformed_body_refused(changes):
    with pytest.raises((TypeError, ValueError)):
        lumped(body(**changes))


def test_duplicate_id_wrong_digest_and_blank_source_refused():
    with pytest.raises(ValueError, match="unique"):
        lumped(body(), body())
    bad_digest = LumpedBodySnapshot("b", 5.0, "0" * 64, "synthetic", 1.0, 1.0)
    with pytest.raises(ValueError, match="digest"):
        lumped(bad_digest)
    with pytest.raises(ValueError, match="source"):
        lumped(LumpedBodySnapshot("b", 5.0, DIGEST, " ", 1.0, 1.0))
