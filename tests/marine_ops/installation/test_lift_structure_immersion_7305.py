"""Splash-zone partial submergence of a spar-stack lift structure row (#7305).

Comparator: the F07 'Suction anchor' cylinder stack restated from the
converted public OrcaFlex example (includes/08_buoys.yml): top cap OD 5, ID 0,
L 0.05; then OD 5, ID 4.9, L 0.95; then 29 cylinders OD 5, ID 4.9, L 1 (m).
Volumes are recomputed here with ``math`` only. The stack axis is taken
vertical; which end enters the water first is a caller input.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    STANDARD_GRAVITY,
    load_lift_structures,
    submerged_volume_m3,
    submerged_weight_at_immersion_n,
    submerged_weight_n,
)

RHO = 1025.0
CAP = math.pi / 4 * 5.0**2 * 0.05  # 0.981748 m3
WALL_PER_M = math.pi / 4 * (5.0**2 - 4.9**2)  # 0.777544 m3/m


@pytest.fixture(scope="module")
def anchor():
    rows = load_lift_structures(DATABASE_DIR)
    return next(row for row in rows if row["id"] == "orcina-f07-suction-anchor")


@pytest.fixture(scope="module")
def cone():
    rows = load_lift_structures(DATABASE_DIR)
    return next(row for row in rows if row["id"] == "orcina-f01-lowered-cone")


def test_cap_end_first(anchor):
    assert submerged_volume_m3(anchor, 0.05, immersed_from="stack_base") == pytest.approx(CAP, rel=1e-12)
    assert submerged_volume_m3(anchor, 1.0, immersed_from="stack_base") == pytest.approx(
        CAP + WALL_PER_M * 0.95, rel=1e-12)
    # part-way into the cap cylinder: linear in the immersed length
    assert submerged_volume_m3(anchor, 0.02, immersed_from="stack_base") == pytest.approx(
        CAP * 0.4, rel=1e-12)


def test_open_end_first(anchor):
    assert submerged_volume_m3(anchor, 1.0, immersed_from="stack_top") == pytest.approx(WALL_PER_M, rel=1e-12)
    assert submerged_volume_m3(anchor, 29.5, immersed_from="stack_top") == pytest.approx(
        WALL_PER_M * 29.5, rel=1e-12)


def test_limits_equal_air_and_full_submergence(anchor):
    for end in ("stack_base", "stack_top"):
        assert submerged_weight_at_immersion_n(anchor, 0.0, immersed_from=end) == pytest.approx(
            anchor["mass_kg"] * STANDARD_GRAVITY, rel=1e-12)
        assert submerged_weight_at_immersion_n(anchor, 30.0, immersed_from=end) == pytest.approx(
            submerged_weight_n(anchor), rel=1e-12)
        assert submerged_weight_at_immersion_n(anchor, 45.0, immersed_from=end) == pytest.approx(
            submerged_weight_n(anchor), rel=1e-12)


def test_spot_weight_half_immersed_open_end_first(anchor):
    # 15 m of wall: V = 0.777544 x 15 = 11.663164 m3
    # W = (190000 - 1025 x 11.663164) x 9.80665 = 1,746,028 N
    expected = (190000.0 - RHO * WALL_PER_M * 15.0) * STANDARD_GRAVITY
    w = submerged_weight_at_immersion_n(anchor, 15.0, immersed_from="stack_top")
    assert w == pytest.approx(expected, rel=1e-12)
    assert w == pytest.approx(1.746028e6, rel=1e-6)


def test_weight_falls_monotonically(anchor):
    ws = [submerged_weight_at_immersion_n(anchor, h, immersed_from="stack_base")
          for h in (0.0, 0.03, 0.5, 5.0, 17.3, 30.0)]
    assert ws == sorted(ws, reverse=True)


def test_lumped_row_is_refused(cone):
    with pytest.raises(ValueError, match="cylinder stack"):
        submerged_volume_m3(cone, 1.0, immersed_from="stack_base")


@pytest.mark.parametrize("kw", [
    dict(immersion_m=-0.1, immersed_from="stack_base"),
    dict(immersion_m=math.nan, immersed_from="stack_base"),
    dict(immersion_m=1.0, immersed_from="bottom"),
])
def test_bad_inputs_are_refused(anchor, kw):
    with pytest.raises(ValueError):
        submerged_volume_m3(anchor, **kw)
