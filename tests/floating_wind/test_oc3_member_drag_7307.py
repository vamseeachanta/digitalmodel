"""OC3-Hywind: HydroDyn member drag as hull quadratic damping (#7307).

The HydroDyn input (``generator_data.yml``, OpenFAST/r-test commit dd5feaaa,
``NRELOffshrBsline5MW_OC3Hywind_HydroDyn.dat`` lines 71-74, 79-80, 88 and
113-115) holds three vertical members on the hull axis: 9.4 m diameter from
z = -120 m to -12 m, a taper to 6.5 m at z = -4 m, and 6.5 m up to z = 10 m,
with SimplCd 0.6 and SimplAxCd 0.

Comparator, written here with ``math`` only and without the code under test:
calm-water strip-theory drag of a vertical column moving with the hull about
its origin at still water level, ``F = 0.5 rho Cd |v| v int D dz`` in surge
and ``M = 0.5 rho Cd |w| w int D |z|^3 dz`` in pitch. The constant sections
are integrated in closed form and the taper by a 20,000-strip midpoint sum.
"""
from __future__ import annotations

import copy

import pytest

from digitalmodel.floating_wind.oc3_orcaflex_spec import (
    build_oc3_spec,
    load_sources,
    member_quadratic_damping,
)


def _hand(rho_te_m3: float) -> tuple[float, float]:
    cd = 0.6
    area = 9.4 * 108.0 + 6.5 * 4.0
    inertia = 9.4 * (120.0**4 - 12.0**4) / 4.0 + 6.5 * 4.0**4 / 4.0
    n = 20000
    for i in range(n):
        z = -12.0 + 8.0 * (i + 0.5) / n
        d = 9.4 + (6.5 - 9.4) * (z + 12.0) / 8.0
        area += d * 8.0 / n
        inertia += d * abs(z) ** 3 * 8.0 / n
    k = 0.5 * rho_te_m3 * cd
    return k * area, k * inertia


@pytest.fixture(scope="module")
def sources():
    return load_sources()


def test_surge_and_pitch_damping_match_strip_theory_by_hand(sources):
    basis, data = sources
    rho = basis["environment"]["water_density"]["value"] / 1000.0
    surge, pitch = _hand(rho)
    b = member_quadratic_damping(data, rho)
    assert b[0] == pytest.approx(surge, rel=1e-8)
    assert b[4] == pytest.approx(pitch, rel=1e-6)
    assert b[1] == b[0] and b[3] == b[4]
    assert b[2] == 0.0 and b[5] == 0.0


def test_spec_carries_the_member_drag(sources):
    basis, data = sources
    spec = build_oc3_spec(basis, data)
    rho = spec["environment"]["water"]["density"]
    surge, pitch = _hand(rho)
    q = spec["fowt"]["hull"]["other_quadratic_damping"]
    assert q[0] == pytest.approx(surge, rel=1e-8) and q[4] == pytest.approx(pitch, rel=1e-6)
    note = spec["fowt"]["source_note"]
    assert "other quadratic damping" in note and "surge-pitch coupling" in note
    assert "drag are not extracted" not in note


def test_member_above_still_water_adds_no_drag(sources):
    _, data = copy.deepcopy(sources)
    base = member_quadratic_damping(data, 1.025)
    # extend the top member (z -4 to 10 m) to 30 m: only its dry part grows
    data["hydrodynamics"]["member_joints"]["value"][3][3] = 30.0
    assert member_quadratic_damping(data, 1.025) == base


def test_off_axis_member_and_axial_drag_are_refused(sources):
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_joints"]["value"][0][1] = 5.0
    with pytest.raises(ValueError, match="not on the vertical hull axis"):
        member_quadratic_damping(data, 1.025)
    _, data = copy.deepcopy(sources)
    data["hydrodynamics"]["member_simple_coefficients"]["value"]["SimplAxCd"] = 0.2
    with pytest.raises(ValueError, match="axial or marine-growth"):
        member_quadratic_damping(data, 1.025)
