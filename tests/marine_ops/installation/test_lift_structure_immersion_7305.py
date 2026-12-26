"""Splash-zone partial submergence of a spar-stack lift structure row (#7305).

Comparator: the F07 'Suction anchor' cylinder stack restated from the
converted public OrcaFlex example (includes/08_buoys.yml), in source order:
top cap OD 5, ID 0, L 0.05; then OD 5, ID 4.9, L 0.95; then 29 cylinders
OD 5, ID 4.9, L 1 (m). OrcaFlex numbers spar cylinders backwards along the
stack axis (help page "6D buoys: Spar buoy and towed fish properties"), so the
first listed (the cap) is at the top and the last listed sits at the stack
base, the lowest local z. Volumes are recomputed here with ``math`` only.
"""

from __future__ import annotations

import datetime
import math
from decimal import Decimal
from pathlib import Path

import numpy as np
import pytest
import yaml

from digitalmodel.marine_ops.installation.lift_structure_cases import (
    DATABASE_DIR,
    ROOT,
    STANDARD_GRAVITY,
    load_lift_structures,
    submerged_volume_m3,
    submerged_weight_at_immersion_n,
    submerged_weight_n,
)

RHO = 1025.0
CAP = math.pi / 4 * 5.0**2 * 0.05  # 0.981748 m3
WALL_PER_M = math.pi / 4 * (5.0**2 - 4.9**2)  # 0.777544 m3/m
F07_BUOYS = (ROOT / "docs/domains/orcaflex/examples/modular/F07/F07 Suction anchor lowering"
             / "includes/08_buoys.yml")


@pytest.fixture(scope="module")
def anchor():
    rows = load_lift_structures(DATABASE_DIR)
    return next(row for row in rows if row["id"] == "orcina-f07-suction-anchor")


@pytest.fixture(scope="module")
def cone():
    rows = load_lift_structures(DATABASE_DIR)
    return next(row for row in rows if row["id"] == "orcina-f01-lowered-cone")


def test_source_puts_the_cap_at_the_top_of_the_stack(anchor):
    # The child buoys named for the top cap sit at local z = 29.975 m. Laying
    # the cylinders from the stack base (z = 0) in OrcaFlex order, last listed
    # first, that z falls in the 0.05 m cap (ID 0), the first cylinder listed.
    source = next(b for b in yaml.safe_load(Path(F07_BUOYS).read_text(encoding="utf-8"))["6DBuoys"]
                  if b["Name"] == "Suction anchor")
    assert [float(v) for v in source["StackBaseCentre"]] == [0.0, 0.0, 0.0]
    assert [float(v) for v in source["InitialAttitude"]] == [0.0, 0.0, 0.0]
    z = 0.0
    at = {}
    for index in reversed(range(len(anchor["cylinders"]))):
        length = anchor["cylinders"][index]["length_m"]
        at[index] = (z, z + length)
        z += length
    for child in anchor["child_buoys"]:
        cz = child["position_on_parent_m"][2]
        holding = [i for i, (lo, hi) in at.items() if lo <= cz <= hi]
        assert holding == [0]
    assert anchor["cylinders"][0]["inner_diameter_m"] == 0.0
    # the open end, at the stack base, enters first under "stack_base"
    assert submerged_volume_m3(anchor, 0.05, immersed_from="stack_base") == pytest.approx(
        WALL_PER_M * 0.05, rel=1e-12)  # 0.038877 m3


def test_cap_end_first(anchor):
    assert submerged_volume_m3(anchor, 0.05, immersed_from="stack_top") == pytest.approx(CAP, rel=1e-12)
    assert submerged_volume_m3(anchor, 1.0, immersed_from="stack_top") == pytest.approx(
        CAP + WALL_PER_M * 0.95, rel=1e-12)  # 1.720415 m3
    # part-way into the cap cylinder: linear in the immersed length
    assert submerged_volume_m3(anchor, 0.02, immersed_from="stack_top") == pytest.approx(
        CAP * 0.4, rel=1e-12)


def test_open_end_first(anchor):
    assert submerged_volume_m3(anchor, 1.0, immersed_from="stack_base") == pytest.approx(WALL_PER_M, rel=1e-12)
    assert submerged_volume_m3(anchor, 29.5, immersed_from="stack_base") == pytest.approx(
        WALL_PER_M * 29.5, rel=1e-12)  # 22.937554 m3


def test_limits_equal_air_and_full_submergence(anchor):
    for end in ("stack_base", "stack_top"):
        assert submerged_weight_at_immersion_n(anchor, 0.0, immersed_from=end) == pytest.approx(
            anchor["mass_kg"] * STANDARD_GRAVITY, rel=1e-12)
        assert submerged_weight_at_immersion_n(anchor, 30.0, immersed_from=end) == pytest.approx(
            submerged_weight_n(anchor), rel=1e-12)
        assert submerged_weight_at_immersion_n(anchor, 45.0, immersed_from=end) == pytest.approx(
            submerged_weight_n(anchor), rel=1e-12)


def test_spot_weight_half_immersed_open_end_first(anchor):
    # 15 m of wall: V = 0.7775442 x 15 = 11.663163 m3
    # W = (190000 - 1025 x 11.663163) x 9.80665 = 1,746,027.5 N
    expected = (190000.0 - RHO * WALL_PER_M * 15.0) * STANDARD_GRAVITY
    w = submerged_weight_at_immersion_n(anchor, 15.0, immersed_from="stack_base")
    assert w == pytest.approx(expected, rel=1e-12)
    assert w == pytest.approx(1.7460275e6, rel=1e-7)


def test_weight_falls_monotonically(anchor):
    for end in ("stack_base", "stack_top"):
        ws = [submerged_weight_at_immersion_n(anchor, h, immersed_from=end)
              for h in (0.0, 0.03, 0.5, 5.0, 17.3, 29.97, 30.0)]
        assert ws == sorted(ws, reverse=True)


def test_numpy_integer_immersion_is_accepted(anchor):
    assert submerged_volume_m3(anchor, np.int64(1), immersed_from="stack_base") == pytest.approx(
        WALL_PER_M, rel=1e-12)
    assert submerged_volume_m3(anchor, np.float32(1.0), immersed_from="stack_top") == pytest.approx(
        CAP + WALL_PER_M * 0.95, rel=1e-6)


def test_lumped_row_is_refused(cone):
    with pytest.raises(ValueError, match="cylinder stack"):
        submerged_volume_m3(cone, 1.0, immersed_from="stack_base")


@pytest.mark.parametrize("immersion", [
    -0.1, -1e-300, math.nan, np.nan, Decimal("NaN"), math.inf, -math.inf,
    True, np.bool_(True), None, "15", 1 + 0j, np.timedelta64(1, "s"),
    datetime.timedelta(seconds=1), np.datetime64("2026-01-01"), np.ma.masked,
    np.array([1.0]),
], ids=repr)
def test_bad_immersion_is_refused(anchor, immersion):
    with pytest.raises((TypeError, ValueError)):
        submerged_volume_m3(anchor, immersion, immersed_from="stack_base")
    with pytest.raises((TypeError, ValueError)):
        submerged_weight_at_immersion_n(anchor, immersion, immersed_from="stack_base")


@pytest.mark.parametrize("end", ["bottom", None, "", "STACK_BASE", " stack_base", ["stack_base"],
                                 np.array(["stack_base", "stack_top"]), True])
def test_bad_end_is_refused(anchor, end):
    with pytest.raises(ValueError, match="immersed_from"):
        submerged_volume_m3(anchor, 1.0, immersed_from=end)


def _with_cylinder(anchor, index, **change):
    row = dict(anchor)
    row["cylinders"] = [dict(c) for c in anchor["cylinders"]]
    row["cylinders"][index].update(change)
    return row


@pytest.mark.parametrize("change", [
    {"length_m": math.nan}, {"length_m": 0.0}, {"length_m": True}, {"length_m": None},
    {"outer_diameter_m": math.nan}, {"outer_diameter_m": "5"}, {"inner_diameter_m": 5.5},
    {"inner_diameter_m": -0.1}, {"inner_diameter_m": np.timedelta64(1, "s")},
], ids=repr)
def test_bad_cylinder_is_refused(anchor, change):
    with pytest.raises((TypeError, ValueError)):
        submerged_volume_m3(_with_cylinder(anchor, -1, **change), 1.0, immersed_from="stack_base")


@pytest.mark.parametrize("field", ["outer_diameter_m", "inner_diameter_m", "length_m"])
def test_missing_cylinder_column_is_refused(anchor, field):
    row = dict(anchor)
    row["cylinders"] = [{k: v for k, v in c.items() if k != field} for c in anchor["cylinders"]]
    with pytest.raises(ValueError, match=field):
        submerged_volume_m3(row, 1.0, immersed_from="stack_base")


@pytest.mark.parametrize("cylinders", [None, [], {}, "cylinders", [None]])
def test_malformed_stack_is_refused(anchor, cylinders):
    row = dict(anchor, cylinders=cylinders)
    with pytest.raises(ValueError):
        submerged_volume_m3(row, 1.0, immersed_from="stack_base")


@pytest.mark.parametrize("change", [
    {"mass_kg": math.nan}, {"mass_kg": None}, {"mass_kg": True}, {"mass_kg": -1.0},
    {"source_environment": {"water_density_kg_m3": math.nan}},
    {"source_environment": {"water_density_kg_m3": 0.0}},
    {"source_environment": {}}, {"source_environment": None},
], ids=repr)
def test_bad_mass_or_density_is_refused(anchor, change):
    with pytest.raises((TypeError, ValueError)):
        submerged_weight_at_immersion_n(dict(anchor, **change), 1.0, immersed_from="stack_base")
