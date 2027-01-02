"""Hand checks of the flooded-barge roll map example (#9478, slice 3)."""

import math
import runpy
from pathlib import Path

import numpy as np
import pytest

EXAMPLE = (
    Path(__file__).resolve().parents[2]
    / "examples/naval_architecture/damaged_barge_roll_map.py"
)
ex = runpy.run_path(str(EXAMPLE))
L, B, KG, DISP = 121.92, 30.48, 7.0, 21327.91


def test_damaged_gm_and_period_by_hand():
    # Box with a 20 x 10 m room open to the sea, mu 0.95 (lost buoyancy).
    volume = DISP / 1.025
    draft = volume / (L * B - 0.95 * 20 * 10)
    inertia = L * B**3 / 12 - 0.95 * 20 * 10**3 / 12
    gm = draft / 2 + inertia / volume - KG
    assert gm == pytest.approx(9.700977, abs=1e-6)
    damaged, water = ex["damaged_condition"]()
    assert damaged.gm_m == pytest.approx(gm, rel=1e-9)
    assert water.depth_m == pytest.approx(draft, rel=1e-9)
    # The hatch 1 m above deck, 10 m off centre, sets the range end.
    assert damaged.downflooding_angle_deg == pytest.approx(13.2389, abs=1e-4)


def test_beam_sea_roll_against_linear_hand_value():
    (row,) = ex["roll_map"]([90], [np.int32(0)])
    tn = math.tau * 0.4 * B / math.sqrt(9.81 * 9.700977)
    assert row["natural_period_s"] == pytest.approx(tn, rel=1e-6)
    # Linear: (kH/2) / |1 - r^2 + 2i zeta r|, r = Tn/T, zeta 0.1: 9.02 deg.
    slope = math.degrees((math.tau / 8) ** 2 / 9.81 / 2)
    r = tn / 8
    linear = slope / abs(complex(1 - r * r, 0.2 * r))
    assert linear == pytest.approx(9.02, abs=0.01)
    # GZ softens past deck-edge immersion at 6.44 deg, so the integrated
    # roll is slightly larger than the linear value.
    assert linear < row["roll_deg"] < 1.02 * linear
    assert row["roll_deg"] == pytest.approx(9.069989, abs=1e-5)
    assert row["margin_deg"] == pytest.approx(13.238876 - 9.069989, abs=1e-5)


def test_map_edges_symmetry_and_speed():
    # 0.1 * 3 * 600 is 180.00000000000003 in floats: it counts as on the edge.
    rows = ex["roll_map"]([0.1 * 3 * 600, 60, 120, 0.0], [0, 4])
    roll = {(r["heading_deg"], r["speed_m_s"]): r["roll_deg"] for r in rows}
    assert roll[(180, 0)] == roll[(180, 4)] == roll[(0, 0)] == 0
    # Same encounter period and sin(heading) at zero speed.
    assert roll[(60, 0)] == pytest.approx(roll[(120, 0)], rel=1e-5)
    assert roll[(60, 4)] == pytest.approx(4.314188, abs=1e-5)
    assert roll[(120, 4)] == pytest.approx(4.154316, abs=1e-5)


def test_refused_cell_keeps_reason():
    (row,) = ex["roll_map"]([90], [0], wave_height_m=3.0)
    assert row["roll_deg"] is None and "governs" in row["note"]


@pytest.mark.parametrize(
    ("headings", "speeds", "extra", "error"),
    [
        ([math.nan], [0], {}, ValueError),
        ([180.1], [0], {}, ValueError),
        ([-1], [0], {}, ValueError),
        ([90], [10.5], {}, ValueError),
        ([True], [0], {}, (TypeError, ValueError)),
        ([90], [np.bool_(False)], {}, (TypeError, ValueError)),
        ([90 + 1j], [0], {}, (TypeError, ValueError)),
        (["90"], [0], {}, (TypeError, ValueError)),
        (np.ma.masked_array([90.0], mask=[True]), [0], {}, (TypeError, ValueError)),
        ([], [0], {}, ValueError),
        ([[90]], [0], {}, ValueError),
        ([None], [0], {}, (TypeError, ValueError)),
        ([90], [0], dict(wave_height_m=math.nan), ValueError),
        ([90], [0], dict(wave_period_s=0), ValueError),
        ([90], [0], dict(wave_period_s=True), TypeError),
    ],
)
def test_malformed_inputs_refused_before_screening(headings, speeds, extra, error):
    with pytest.raises(error):
        ex["roll_map"](headings, speeds, **extra)


def test_speed_on_its_upper_edge_is_accepted():
    # 1.1 * 9.0909... is 10.000000000000002: on the 10 m/s edge. Beam seas ignore speed.
    (row,) = ex["roll_map"]([90], [1.1 * 9.0909090909090909])
    assert row["roll_deg"] == pytest.approx(9.069989, abs=1e-5)
