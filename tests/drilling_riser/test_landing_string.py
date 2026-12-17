"""Value tests for the landing-string axial force ledger (issue 3946, first slice).

Comparators use ``math`` only and do not reuse the module's equations:

* stretch of a uniform bar hanging in air under self-weight plus an end load,
  ``delta = P L/(E A) + w L**2/(2 E A)``;
* hook load by Archimedes, ``W_air - rho_o g V_displaced`` plus the supplied
  bottom effective force;
* true wall tension marched up the steel only, with the hydrostatic pressure
  forces on each shoulder (pressure-area method).

All inputs are generic and marked ``assumed``; they describe no real string.
"""

from __future__ import annotations

import math

import pytest

from digitalmodel.drilling_riser.landing_string import (
    LandingStringCase,
    Payload,
    Quantity,
    StringSection,
    analyse_landing_string,
)

SRC = "generic test input, issue 3946"
G = 9.80665  # NIST standard acceleration of gravity, exact conventional value


def q(value: float, unit: str) -> Quantity:
    return Quantity(value, unit, "assumed", SRC)


def section(
    name: str,
    od: float,
    wall: float,
    length: float,
    rho: float = 7850.0,
    e: float = 2.07e11,
) -> StringSection:
    return StringSection(
        name, q(od, "m"), q(wall, "m"), q(length, "m"), q(rho, "kg/m3"), q(e, "Pa")
    )


def case(
    sections,
    *,
    payload=0.0,
    rho_i=0.0,
    rho_o=0.0,
    p_s=0.0,
    overpull=0.0,
    basis="effective",
) -> LandingStringCase:
    return LandingStringCase(
        sections=tuple(sections),
        payload=Payload(q(payload, "N"), basis),
        internal_fluid_density=q(rho_i, "kg/m3"),
        external_fluid_density=q(rho_o, "kg/m3"),
        internal_surface_pressure=q(p_s, "Pa"),
        overpull=q(overpull, "N"),
        gravity=q(G, "m/s2"),
    )


def areas(od: float, wall: float) -> tuple[float, float, float]:
    a_o = math.pi * od**2 / 4
    a_i = math.pi * (od - 2 * wall) ** 2 / 4
    return a_o, a_i, a_o - a_i


# --- closed forms -------------------------------------------------------------


def test_stretch_in_air_matches_hanging_bar_closed_form():
    od, wall, length, rho, e, p = 0.168275, 0.0127, 1500.0, 7850.0, 2.07e11, 2.0e5
    res = analyse_landing_string(
        case([section("S1", od, wall, length, rho, e)], payload=p)
    )
    _, _, a_s = areas(od, wall)
    w = rho * G * a_s
    expected = p * length / (e * a_s) + w * length**2 / (2 * e * a_s)
    assert res.axial_force_stretch_m == pytest.approx(expected, rel=1e-12)
    assert res.hook_load_n == pytest.approx(p + w * length, rel=1e-12)
    top = res.sections[0]
    assert top.axial_stress_top_pa == pytest.approx((p + w * length) / a_s, rel=1e-12)
    assert top.axial_stress_bottom_pa == pytest.approx(p / a_s, rel=1e-12)


def test_hand_value_single_section_in_air():
    # A_s = 0.01 m2 exactly: rho 1000 kg/m3, L 100 m, E 1e9 Pa, end load 1000 N.
    # weight = 1000 * 9.80665 * 0.01 * 100 = 9806.65 N; hook = 10806.65 N;
    # stretch = (1000 + 9806.65/2) * 100 / (1e9 * 0.01) = 0.0590332... m.
    od = math.sqrt(4 * 0.02 / math.pi)
    wall = (od - math.sqrt(4 * 0.01 / math.pi)) / 2
    res = analyse_landing_string(
        case([section("S1", od, wall, 100.0, 1000.0, 1e9)], payload=1000.0)
    )
    assert res.hook_load_n == pytest.approx(10806.65, rel=1e-12)
    assert res.axial_force_stretch_m == pytest.approx(0.0590332500, rel=1e-9)


def test_hook_load_is_air_weight_less_archimedes_buoyancy():
    od, wall, length = 0.168275, 0.0127, 2000.0
    rho_s, rho_i, rho_o, payload, overpull = 7850.0, 1030.0, 1250.0, 1.5e5, 4.0e5
    res = analyse_landing_string(
        case(
            [section("S1", od, wall, length, rho_s)],
            payload=payload,
            rho_i=rho_i,
            rho_o=rho_o,
            p_s=3.0e7,
            overpull=overpull,
        )
    )
    a_o, a_i, a_s = areas(od, wall)
    w_air = G * length * (rho_s * a_s + rho_i * a_i)
    buoyancy = rho_o * G * a_o * length
    assert res.hook_load_n == pytest.approx(
        w_air - buoyancy + payload + overpull, rel=1e-12
    )


def test_wall_tension_matches_pressure_area_march_over_two_sections():
    upper, lower = (0.168275, 0.0127, 1200.0), (0.1397, 0.0092, 800.0)
    rho_s, rho_i, rho_o, p_s, payload = 7850.0, 1100.0, 1300.0, 2.0e7, 1.2e5
    res = analyse_landing_string(
        case(
            [section("U", *upper), section("L", *lower)],
            payload=payload,
            rho_i=rho_i,
            rho_o=rho_o,
            p_s=p_s,
        )
    )
    ao_u, ai_u, as_u = areas(upper[0], upper[1])
    ao_l, ai_l, as_l = areas(lower[0], lower[1])
    z_b, z_j = 2000.0, 1200.0
    p_o = lambda z: rho_o * G * z  # noqa: E731
    p_i = lambda z: p_s + rho_i * G * z  # noqa: E731
    # Closed bottom: the payload interface carries the effective force plus the
    # end pressures on the wall's own end area convention (Te = Tw - p_i A_i + p_o A_o).
    tw_bottom = payload - p_o(z_b) * ao_l + p_i(z_b) * ai_l
    tw_joint_lower = tw_bottom + rho_s * G * as_l * (z_b - z_j)
    # Shoulder at the joint: external pressure lifts the downward-facing annulus,
    # internal pressure pulls on the bore step.
    tw_joint_upper = (
        tw_joint_lower - p_o(z_j) * (ao_u - ao_l) + p_i(z_j) * (ai_u - ai_l)
    )
    tw_top = tw_joint_upper + rho_s * G * as_u * z_j
    u, lo = res.sections
    assert lo.wall_tension_bottom_n == pytest.approx(tw_bottom, rel=1e-12)
    assert lo.wall_tension_top_n == pytest.approx(tw_joint_lower, rel=1e-12)
    assert u.wall_tension_bottom_n == pytest.approx(tw_joint_upper, rel=1e-12)
    assert u.wall_tension_top_n == pytest.approx(tw_top, rel=1e-12)
    # Capped top with zero external gauge pressure: hook = Tw - p_s A_i.
    assert res.hook_load_n == pytest.approx(tw_top - p_s * ai_u, rel=1e-12)
    # Effective tension is continuous at the joint; wall tension is not.
    assert u.effective_tension_bottom_n == pytest.approx(
        lo.effective_tension_top_n, rel=1e-12
    )
    assert u.wall_tension_bottom_n != pytest.approx(lo.wall_tension_top_n, rel=1e-6)
    assert u.depth_bottom_m == pytest.approx(
        z_j
    ) and lo.depth_bottom_m == pytest.approx(z_b)


def test_surface_pressure_raises_wall_tension_not_hook_load():
    s = [section("S1", 0.168275, 0.0127, 1000.0)]
    base = analyse_landing_string(case(s, payload=1e5, rho_i=1000.0, rho_o=1025.0))
    pres = analyse_landing_string(
        case(s, payload=1e5, rho_i=1000.0, rho_o=1025.0, p_s=1.0e7)
    )
    _, a_i, a_s = areas(0.168275, 0.0127)
    assert pres.hook_load_n == pytest.approx(base.hook_load_n, rel=1e-12)
    d_top = pres.sections[0].wall_tension_top_n - base.sections[0].wall_tension_top_n
    assert d_top == pytest.approx(1.0e7 * a_i, rel=1e-12)
    assert pres.sections[0].axial_stress_top_pa - base.sections[
        0
    ].axial_stress_top_pa == pytest.approx(1.0e7 * a_i / a_s, rel=1e-9)


def test_overpull_reacts_at_bottom_and_raises_every_section():
    s = [section("U", 0.168275, 0.0127, 500.0), section("L", 0.1397, 0.0092, 500.0)]
    base = analyse_landing_string(case(s, payload=1e5, rho_o=1025.0))
    pulled = analyse_landing_string(case(s, payload=1e5, rho_o=1025.0, overpull=2.5e5))
    for a, b in zip(base.sections, pulled.sections):
        assert (
            b.effective_tension_bottom_n - a.effective_tension_bottom_n
            == pytest.approx(2.5e5)
        )
        assert b.wall_tension_top_n - a.wall_tension_top_n == pytest.approx(2.5e5)
    assert pulled.hook_load_n - base.hook_load_n == pytest.approx(2.5e5)


def test_stretch_uses_wall_tension_and_sums_sections():
    s = [
        section("U", 0.168275, 0.0127, 700.0),
        section("L", 0.1397, 0.0092, 300.0, e=2.0e11),
    ]
    res = analyse_landing_string(
        case(s, payload=1e5, rho_i=1000.0, rho_o=1200.0, p_s=5e6)
    )
    total = 0.0
    for sec, (od, wall, length, e) in zip(
        res.sections,
        [(0.168275, 0.0127, 700.0, 2.07e11), (0.1397, 0.0092, 300.0, 2.0e11)],
    ):
        _, _, a_s = areas(od, wall)
        w = 7850.0 * G * a_s
        exp = sec.wall_tension_bottom_n * length / (e * a_s) + w * length**2 / (
            2 * e * a_s
        )
        assert sec.stretch_m == pytest.approx(exp, rel=1e-12)
        total += exp
    assert res.axial_force_stretch_m == pytest.approx(total, rel=1e-12)


# --- unit checks and input rejection -----------------------------------------


@pytest.mark.parametrize(
    "field,bad",
    [
        ("wall", Quantity(12.7, "mm", "assumed", SRC)),
        ("wall", Quantity(0.0127, "m", "estimated", SRC)),
        ("wall", Quantity(0.0127, "m", "cited", "  ")),
        ("wall", Quantity(float("nan"), "m", "assumed", SRC)),
        ("wall", Quantity(True, "m", "assumed", SRC)),
        ("wall", Quantity(0.09, "m", "assumed", SRC)),
        ("length", Quantity(-1.0, "m", "assumed", SRC)),
        ("rho", Quantity(7.85, "g/cm3", "assumed", SRC)),
        ("e", Quantity(0.0, "Pa", "assumed", SRC)),
    ],
)
def test_section_input_rejected(field, bad):
    good = {
        "wall": q(0.0127, "m"),
        "length": q(100.0, "m"),
        "rho": q(7850.0, "kg/m3"),
        "e": q(2.07e11, "Pa"),
    }
    good[field] = bad
    sec = StringSection(
        "S1", q(0.168275, "m"), good["wall"], good["length"], good["rho"], good["e"]
    )
    with pytest.raises(ValueError):
        analyse_landing_string(case([sec]))


def test_case_level_inputs_rejected():
    s = [section("S1", 0.168275, 0.0127, 100.0)]
    with pytest.raises(ValueError, match="load_basis"):
        analyse_landing_string(case(s, basis="air"))
    with pytest.raises(ValueError, match="load_basis"):
        analyse_landing_string(case(s, basis=""))
    with pytest.raises(ValueError):
        analyse_landing_string(case(s, overpull=-1.0))
    with pytest.raises(ValueError):
        analyse_landing_string(case(s, rho_o=-1.0))
    with pytest.raises(ValueError):
        analyse_landing_string(case([]))
    bad_g = case(s)
    bad_g = LandingStringCase(
        bad_g.sections,
        bad_g.payload,
        bad_g.internal_fluid_density,
        bad_g.external_fluid_density,
        bad_g.internal_surface_pressure,
        bad_g.overpull,
        q(9.80665, "m/s^2"),
    )
    with pytest.raises(ValueError, match="gravity"):
        analyse_landing_string(bad_g)
