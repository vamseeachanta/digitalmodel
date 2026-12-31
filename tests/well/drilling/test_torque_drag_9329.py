"""Soft-string torque and drag (#9329): closed-form and conservation checks.

Comparators (class per the reproducibility rule):
* closed-form: vertical buoyed weight; straight inclined section
  ``w L (cos(theta) +/- mu sin(theta))``; weightless arc
  ``F_top / F_bit = exp(+/- mu phi)`` (capstan) and torque ``mu r F phi``;
* conservation: rotating hook load equals buoyed weight per metre times the
  minimum-curvature TVD from ``digitalmodel.well.wellpath.workflow``;
* numerical: halving the element length moves results by less than 1 %.
A published worked example is not pinned: no source with verifiable inputs
and printed results was reachable when the test was written.
"""

from __future__ import annotations

import math

import numpy as np
import pytest

from digitalmodel.well.drilling import torque_drag
from digitalmodel.well.drilling.torque_drag import (
    StringSection,
    soft_string_profile,
    soft_string_torque_drag,
)
from digitalmodel.well.wellpath.workflow import _minimum_curvature_survey

RHO_MUD = 1200.0
BF = 1.0 - RHO_MUD / 7850.0


def _common(**kw):
    base = dict(
        mud_density_kg_m3=RHO_MUD,
        friction_cased=0.25,
        friction_open=0.25,
        casing_shoe_md_m=0.0,
    )
    base.update(kw)
    return base


def test_vertical_hook_load_equals_buoyed_weight():
    survey = [(0.0, 0.0, 0.0), (3000.0, 0.0, 0.0)]
    sections = [StringSection(3000.0, 300.0, 0.127, 0.168)]
    out = soft_string_torque_drag(survey, sections, **_common())
    expected = 300.0 * 3000.0 * BF / 1e3
    assert out["buoyed_string_weight_kn"] == pytest.approx(expected, rel=1e-12)
    for key in ("pull_out", "run_in", "rotate_off_bottom"):
        assert out[f"hook_load_{key}_kn"] == pytest.approx(expected, rel=1e-12)
    assert out["surface_torque_off_bottom_knm"] == pytest.approx(0.0, abs=1e-12)


def test_straight_inclined_closed_form_with_shoe():
    theta = math.radians(30.0)
    w_b = 250.0 * BF
    survey = [(0.0, 30.0, 45.0), (2500.0, 30.0, 45.0)]
    sections = [StringSection(2000.0, 250.0, 0.127, 0.16)]
    out = soft_string_torque_drag(
        survey,
        sections,
        **_common(friction_cased=0.2, friction_open=0.35, casing_shoe_md_m=800.0),
    )
    lc, lo = 800.0, 1200.0
    pick = (
        w_b
        * (
            lc * (math.cos(theta) + 0.2 * math.sin(theta))
            + lo * (math.cos(theta) + 0.35 * math.sin(theta))
        )
        / 1e3
    )
    slack = (
        w_b
        * (
            lc * (math.cos(theta) - 0.2 * math.sin(theta))
            + lo * (math.cos(theta) - 0.35 * math.sin(theta))
        )
        / 1e3
    )
    rot = w_b * 2000.0 * math.cos(theta) / 1e3
    torque = w_b * math.sin(theta) * 0.08 * (0.2 * lc + 0.35 * lo) / 1e3
    assert out["hook_load_pull_out_kn"] == pytest.approx(pick, rel=1e-10)
    assert out["hook_load_run_in_kn"] == pytest.approx(slack, rel=1e-10)
    assert out["hook_load_rotate_off_bottom_kn"] == pytest.approx(rot, rel=1e-10)
    assert out["surface_torque_off_bottom_knm"] == pytest.approx(torque, rel=1e-10)


@pytest.mark.parametrize(
    "survey",
    [
        [(0.0, 0.0, 0.0), (600.0, 60.0, 0.0)],  # planar build
        [(0.0, 40.0, 10.0), (500.0, 80.0, 70.0)],  # 3D arc
    ],
)
def test_weightless_arc_capstan(survey):
    t1 = (
        math.sin(math.radians(survey[0][1])) * math.cos(math.radians(survey[0][2])),
        math.sin(math.radians(survey[0][1])) * math.sin(math.radians(survey[0][2])),
        math.cos(math.radians(survey[0][1])),
    )
    t2 = (
        math.sin(math.radians(survey[1][1])) * math.cos(math.radians(survey[1][2])),
        math.sin(math.radians(survey[1][1])) * math.sin(math.radians(survey[1][2])),
        math.cos(math.radians(survey[1][1])),
    )
    phi = math.acos(sum(a * b for a, b in zip(t1, t2)))
    length = survey[1][0]
    sections = [StringSection(length, 0.0, 0.127, 0.17)]
    mu = 0.3
    kw = _common(friction_cased=mu, friction_open=mu)
    pull = soft_string_profile(
        survey,
        sections,
        mode="pull_out",
        bit_force_kn=100.0,
        max_element_length_m=5.0,
        **kw,
    )
    run = soft_string_profile(
        survey,
        sections,
        mode="run_in",
        bit_force_kn=100.0,
        max_element_length_m=5.0,
        **kw,
    )
    rot = soft_string_profile(
        survey,
        sections,
        mode="rotate",
        bit_force_kn=100.0,
        bit_torque_knm=2.0,
        max_element_length_m=5.0,
        **kw,
    )
    assert pull.hook_load_kn / 100.0 == pytest.approx(math.exp(mu * phi), rel=1e-5)
    assert run.hook_load_kn / 100.0 == pytest.approx(math.exp(-mu * phi), rel=1e-5)
    assert rot.hook_load_kn == pytest.approx(100.0, rel=1e-12)
    assert rot.surface_torque_knm == pytest.approx(
        2.0 + mu * 0.085 * 100.0 * phi, rel=1e-9
    )


def _build_hold_survey():
    stations = [(0.0, 0.0, 0.0), (500.0, 0.0, 0.0)]
    md, inc, azi = 500.0, 0.0, 0.0
    while inc < 60.0:  # 3 deg/30 m build with a turn
        md += 30.0
        inc += 3.0
        azi += 1.5
        stations.append((md, inc, azi))
    stations.append((md + 1500.0, inc, azi))
    stations.append((md + 1800.0, inc - 9.0, azi))  # drop at the end
    return stations


def _build_hold_sections(survey):
    total = survey[-1][0] - 40.0
    return [
        StringSection(150.0, 1450.0, 0.2032, None),  # BHA, listed from the bit
        StringSection(total - 150.0, 290.0, 0.127, 0.1683),
    ]


def test_rotating_hook_load_conserves_tvd_projection():
    survey = _build_hold_survey()
    sections = [StringSection(survey[-1][0], 290.0, 0.127, 0.1683)]
    out = soft_string_torque_drag(
        survey, sections, **_common(casing_shoe_md_m=1200.0, friction_open=0.35)
    )
    rows = _minimum_curvature_survey(
        [
            {"measured_depth_m": m, "inclination_deg": i, "azimuth_deg": a}
            for m, i, a in survey
        ],
        30.0,
    )
    expected = 290.0 * BF * rows[-1]["tvd"] / 1e3
    assert out["hook_load_rotate_off_bottom_kn"] == pytest.approx(expected, rel=1e-10)
    assert out["hook_load_pull_out_kn"] > expected > out["hook_load_run_in_kn"]
    assert out["surface_torque_off_bottom_knm"] > 0.0


def test_halving_element_length_within_one_percent():
    survey = _build_hold_survey()
    sections = _build_hold_sections(survey)
    kw = _common(
        casing_shoe_md_m=1200.0,
        friction_open=0.35,
        bit_weight_kn=80.0,
        bit_torque_knm=3.0,
    )
    coarse = soft_string_torque_drag(survey, sections, max_element_length_m=30.0, **kw)
    fine = soft_string_torque_drag(survey, sections, max_element_length_m=15.0, **kw)
    assert fine["element_count"] > coarse["element_count"]
    for key in (
        "hook_load_pull_out_kn",
        "hook_load_run_in_kn",
        "hook_load_rotate_off_bottom_kn",
        "hook_load_rotate_on_bottom_kn",
        "surface_torque_off_bottom_knm",
        "surface_torque_on_bottom_knm",
    ):
        assert fine[key] == pytest.approx(coarse[key], rel=0.01), key


def test_tension_opposes_weight_in_build_and_adds_in_drop():
    # Same arc geometry mirrored: build 30->60 deg versus drop 60->30 deg.
    sections = [StringSection(400.0, 300.0, 0.127, 0.17)]
    kw = _common(friction_cased=0.3, friction_open=0.3)
    build = [(0.0, 30.0, 0.0), (400.0, 60.0, 0.0)]
    drop = [(0.0, 60.0, 0.0), (400.0, 30.0, 0.0)]
    # A large tension from below pulls the string to the high side in a build,
    # against the weight; in a drop the curvature centre is on the low side.
    b = soft_string_profile(build, sections, mode="pull_out", bit_force_kn=300.0, **kw)
    d = soft_string_profile(drop, sections, mode="pull_out", bit_force_kn=300.0, **kw)
    # Both arcs have the same TVD change, so the axial weight is equal and the
    # difference is friction: N = |F k - w sin| in the build, F k + w sin in the drop.
    assert d.hook_load_kn > b.hook_load_kn


def test_profile_is_surface_to_bit_and_monotone_in_vertical():
    survey = [(0.0, 0.0, 0.0), (1000.0, 0.0, 0.0)]
    prof = soft_string_profile(
        survey, [StringSection(1000.0, 200.0, 0.1, None)], mode="pull_out", **_common()
    )
    assert prof.measured_depth_m[0] == 0.0
    assert prof.measured_depth_m[-1] == pytest.approx(1000.0)
    assert prof.axial_force_kn[-1] == 0.0
    assert all(a >= b for a, b in zip(prof.axial_force_kn, prof.axial_force_kn[1:]))


@pytest.mark.parametrize(
    "change, message",
    [
        (dict(survey=[(10.0, 0.0, 0.0), (100.0, 0.0, 0.0)]), "measured depth 0"),
        (dict(survey=[(0.0, 0.0, 0.0), (0.0, 0.0, 0.0)]), "increase"),
        (dict(survey=[(0.0, 0.0, 0.0), (100.0, 190.0, 0.0)]), "between 0 and 180"),
        (dict(sections=[StringSection(200.0, 100.0, 0.1)]), "exceeds"),
        (dict(sections=[StringSection(50.0, -1.0, 0.1)]), ">= 0"),
        (dict(friction_open=-0.1), ">= 0"),
        (dict(mud_density_kg_m3=float("nan")), "finite"),
        (dict(bit_weight_kn=-5.0), "bit_weight_kn"),
    ],
)
def test_input_errors(change, message):
    args = dict(
        survey=[(0.0, 0.0, 0.0), (100.0, 0.0, 0.0)],
        sections=[StringSection(100.0, 100.0, 0.1)],
    )
    kw = _common()
    for key, value in change.items():
        if key in args:
            args[key] = value
        else:
            kw[key] = value
    with pytest.raises(ValueError, match=message):
        soft_string_torque_drag(args["survey"], args["sections"], **kw)


def test_mode_must_be_known():
    with pytest.raises(ValueError, match="mode"):
        soft_string_profile(
            [(0, 0, 0), (10, 0, 0)],
            [StringSection(10.0, 1.0, 0.1)],
            mode="slide",
            **_common(),
        )


def test_mapping_inputs_accepted():
    survey = [
        {"measured_depth_m": 0.0, "inclination_deg": 0.0, "azimuth_deg": 0.0},
        {"measured_depth_m": 100.0, "inclination_deg": 0.0, "azimuth_deg": 0.0},
    ]
    sections = [{"length_m": 100.0, "weight_in_air_n_per_m": 100.0, "od_m": 0.1}]
    out = soft_string_torque_drag(survey, sections, **_common())
    assert out["hook_load_pull_out_kn"] == pytest.approx(100.0 * 100.0 * BF / 1e3)
    assert out["limits"] and "SPE-11380-PA" in out["method"]


@pytest.mark.parametrize(
    "survey",
    [
        # Codex thread r5072856882: returned -3.951 kN rotating hook load.
        [(0.0, 0.0, 0.0), (100.0, 180.0, 0.0)],
        # horizontal reversal: inclination 90 deg, azimuth turned by 180 deg
        [(0.0, 0.0, 0.0), (50.0, 90.0, 0.0), (150.0, 90.0, 180.0)],
        [(0.0, 0.0, 0.0), (100.0, 179.5, 0.0)],
    ],
)
def test_near_180_degree_interval_dogleg_is_rejected(survey):
    message = "ill-conditioned near 180 deg.*undetermined at 180 deg.*add intermediate survey stations"
    with pytest.raises(ValueError, match=message):
        soft_string_torque_drag(
            survey, [StringSection(100.0, 300.0, 0.127)], **_common()
        )


def test_intermediate_stations_resolve_a_u_turn():
    # The same 180 deg turn split into two 90 deg intervals of one arc.
    # A semicircle from straight down to straight up has zero net TVD, so
    # the rotating hook load is zero (conservation); the arc length is 100 m.
    survey = [(0.0, 0.0, 0.0), (50.0, 90.0, 0.0), (100.0, 180.0, 0.0)]
    out = soft_string_torque_drag(
        survey, [StringSection(100.0, 300.0, 0.127)], **_common()
    )
    assert out["hook_load_rotate_off_bottom_kn"] == pytest.approx(0.0, abs=1e-9)
    assert out["hook_load_pull_out_kn"] > 0.0
    # just under the limit the single-interval result still conserves TVD
    beta = math.radians(178.9)
    tvd = (100.0 / beta) * math.sin(beta)
    one = soft_string_torque_drag(
        [(0.0, 0.0, 0.0), (100.0, 178.9, 0.0)],
        [StringSection(100.0, 300.0, 0.127)],
        **_common(),
    )
    assert one["hook_load_rotate_off_bottom_kn"] == pytest.approx(
        300.0 * BF * tvd / 1e3, rel=1e-9
    )


def test_section_lengths_that_do_not_sum_exactly_leave_no_sliver():
    # 200 + 0.2157052 - 200 - 0.2157052 is about 5e-15 in binary64, so the top
    # section's top fell just below the surface and no section covered the
    # sliver above it (StopIteration). Found by the website parity sweep.
    sections = [StringSection(200.0, 730.0, 0.127), StringSection(0.2157052, 284.7, 0.127)]
    out = soft_string_torque_drag(
        [(0.0, 0.0, 0.0), (500.0, 0.0, 0.0)], sections, **_common()
    )
    buoyed = (730.0 * 200.0 + 284.7 * 0.2157052) * BF / 1e3
    assert out["buoyed_string_weight_kn"] == pytest.approx(buoyed, rel=1e-12)
    for key in ("hook_load_pull_out_kn", "hook_load_run_in_kn", "hook_load_rotate_off_bottom_kn"):
        assert out[key] == pytest.approx(buoyed, rel=1e-9)


def test_rotating_contact_reversal_in_build():
    survey = [(0, 0, 0), (1000, 0, 0), (1030, 3, 0)]
    sections = [StringSection(150, 1450, 0.2032), StringSection(880, 290, 0.127, 0.1683)]
    kw = _common(friction_open=0.30)
    # Hand integration of the rotating force balance on the 30 m arc.
    # F/R = w_b (sin(phi) - sin(theta)), lateral weight = -w_b sin(theta).
    phi = math.radians(3)
    switch = math.asin(math.sin(phi) / 2)

    def primitive(theta):
        return theta * math.sin(phi) + 2 * math.cos(theta)

    normal = 1450 * BF * (30 / phi) * (2 * primitive(switch) - primitive(0) - primitive(phi))
    expected = 0.30 * 0.1016 * normal / 1000
    result = soft_string_torque_drag(survey, sections, **kw)
    profile = soft_string_profile(survey, sections, mode="rotate", **kw)
    assert result["surface_torque_off_bottom_knm"] == pytest.approx(expected, rel=1e-4)
    assert profile.surface_torque_knm == pytest.approx(expected, rel=1e-4)


def test_finite_azimuth_change_uses_exact_dogleg():
    # The horizontal components are perpendicular, so only cos(i)^2 remains.
    profile = soft_string_profile(
        [(0, 1, 0), (30, 1, 90)], [StringSection(30, 0, 0.127, 0.17)],
        mode="rotate", bit_force_kn=100, max_element_length_m=30, **_common(friction_open=0.30),
    )
    dogleg = math.acos(math.cos(math.radians(1)) ** 2)
    assert profile.surface_torque_knm == pytest.approx(0.30 * 0.085 * 100 * dogleg)
    assert "small-angle approximation" in torque_drag.__doc__
    assert "cos(da)" in torque_drag.__doc__


def _planar_build_normal(stations, w_b, bit_force=0.0):
    """Hand integral of |F/R - w_b sin(theta)| over planar build arcs, from the bit up.

    On an arc of radius R from theta1 to theta2 the rotating tension is
    F(theta) = F_bottom + w_b R (sin(theta2) - sin(theta)), so the in-plane
    load per metre is F_bottom/R + w_b sin(theta2) - 2 w_b sin(theta).
    """
    force = bit_force
    total = 0.0
    for (md1, inc1), (md2, inc2) in reversed(list(zip(stations, stations[1:]))):
        t1, t2 = math.radians(inc1), math.radians(inc2)
        if t1 == t2:
            total += w_b * math.sin(t1) * (md2 - md1)
            continue
        radius = (md2 - md1) / (t2 - t1)
        const = force / radius + w_b * math.sin(t2)

        def primitive(t, const=const):
            return const * t + 2.0 * w_b * math.cos(t)

        cuts = [t1, t2]
        ratio = const / (2.0 * w_b)
        if -1.0 <= ratio <= 1.0 and t1 < math.asin(ratio) < t2:
            cuts.insert(1, math.asin(ratio))
        total += radius * sum(abs(primitive(b) - primitive(a)) for a, b in zip(cuts, cuts[1:]))
        force += w_b * radius * (math.sin(t2) - math.sin(t1))
    return total


@pytest.mark.parametrize(
    "stations, length, element_lengths, reviewer_knm",
    [
        # The second reader's repros (#9505 round 2): 2.51 % and 1.25 % low before.
        ([(0, 0), (1000, 0), (1040, 20), (1100, 45)], 1100, (60, 30), 0.182340899),
        ([(0, 0), (1000, 0), (1030, 17), (1060, 37)], 1060, (30, 15), 0.079238527),
    ],
)
def test_rotating_reversal_near_element_top_is_integrated(
    stations, length, element_lengths, reviewer_knm
):
    survey = [(md, inc, 0.0) for md, inc in stations]
    sections = [StringSection(length, 290.0, 0.127)]
    kw = _common(friction_open=0.30)
    expected = 0.30 * 0.0635 * _planar_build_normal(stations, 290.0 * BF) / 1e3
    assert expected == pytest.approx(reviewer_knm, rel=1e-8)
    for max_len in element_lengths:
        out = soft_string_torque_drag(survey, sections, max_element_length_m=max_len, **kw)
        profile = soft_string_profile(
            survey, sections, mode="rotate", max_element_length_m=max_len, **kw
        )
        assert out["surface_torque_off_bottom_knm"] == pytest.approx(expected, rel=1e-9)
        assert profile.surface_torque_knm == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("max_len", [30, 15, 10, 5])
def test_rotating_reversal_for_both_buoyancy_signs(max_len):
    # With zero bit force, reversing w_b also reverses the tension. The
    # absolute contact load on this planar build is identical for both.
    survey = [(0, 0, 0), (30, 3, 0)]
    sections = [StringSection(30, 100, 0.2)]
    normal = _planar_build_normal([(0, 0), (30, 3)], 100 / 9)
    expected = 0.30 * 0.1 * normal / 1000
    for mud in (1600, 2000):
        kw = _common(
            steel_density_kg_m3=1800, mud_density_kg_m3=np.int32(mud),
            friction_open=0.30, max_element_length_m=max_len,
        )
        out = soft_string_torque_drag(survey, sections, **kw)
        profile = soft_string_profile(survey, sections, mode="rotate", **kw)
        assert out["surface_torque_off_bottom_knm"] == pytest.approx(expected, rel=1e-9)
        assert profile.surface_torque_knm == pytest.approx(expected, rel=1e-9)


@pytest.mark.parametrize("field", ["ta", "tb", "delta", "weight", "f_top", "midpoint"])
def test_rotating_normal_checks_inputs_before_straight_return(field):
    tangent = (0, 0, 1)
    args = dict(ta=tangent, tb=tangent, delta=0, weight=1, f_top=0, midpoint=0)
    for bad in (
        True, np.bool_(False), np.ma.masked, math.nan, math.inf, None,
        np.timedelta64(1, "s"), np.datetime64("2026-01-01"), 1j, "bad",
    ):
        args[field] = (0, 0, bad) if field in ("ta", "tb") else bad
        with pytest.raises((TypeError, ValueError), match=field):
            torque_drag._rotating_normal(**args)


def test_rotating_torque_near_3d_reversal_does_not_depend_on_element_length():
    # Turning build with low tension: the in-plane load crosses zero near an
    # element end while the out-of-plane weight stays. A 400,000-step
    # trapezoid integration of |F dt/ds + w_b (k - (k.t) t)| along the arcs
    # gives 0.0361869610 kN m.
    survey = [(0, 0, 0), (1000, 0, 0), (1030, 6, 40), (1060, 14, 100)]
    sections = [StringSection(1060, 290.0, 0.127)]
    kw = _common(friction_open=0.30)
    values = [
        soft_string_profile(
            survey, sections, mode="rotate", max_element_length_m=max_len, **kw
        ).surface_torque_knm
        for max_len in (30, 15, 1)
    ]
    for value in values:
        assert value == pytest.approx(0.0361869610, rel=1e-8)


@pytest.mark.parametrize("inclination_deg", [10.0, 40.0, 89.0])
@pytest.mark.parametrize("max_len", [30.0, 10.0, 5.0, 1.0])
def test_rotating_torque_on_straight_inclined_string_keeps_lateral_weight(
    inclination_deg, max_len
):
    # Identical station tangents can give a dot product of 0.9999999999999999,
    # whose acos (1.49e-8 rad) passed the straight-element cutoff and dropped
    # the lateral weight. Closed form for a straight string in rotation:
    # M = mu r w_b L sin(theta); at 40 deg 0.30 x 0.0635 x 290 x BF x 30 x
    # sin(40 deg) / 1000 = 0.090247196 kN m.
    survey = [(0, inclination_deg, 0), (30, inclination_deg, 0)]
    sections = [StringSection(30, 290.0, 0.127)]
    kw = _common(friction_open=0.30, max_element_length_m=max_len)
    expected = 0.30 * 0.0635 * 290.0 * BF * 30.0 * math.sin(math.radians(inclination_deg)) / 1e3
    out = soft_string_torque_drag(survey, sections, **kw)
    profile = soft_string_profile(survey, sections, mode="rotate", **kw)
    assert out["surface_torque_off_bottom_knm"] == pytest.approx(expected, rel=1e-12)
    assert profile.surface_torque_knm == pytest.approx(expected, rel=1e-12)


def test_straight_string_reference_value_at_40_degrees():
    expected = 0.30 * 0.0635 * 290.0 * BF * 30.0 * math.sin(math.radians(40.0)) / 1e3
    assert expected == pytest.approx(0.090247196, rel=1e-8)


def test_angle_between_identical_tangents_is_exactly_zero():
    t = torque_drag._tangent(40.0, 0.0)
    assert torque_drag._angle(t, t) == 0.0
    # 90 deg and a near-antiparallel pair keep their values.
    assert torque_drag._angle((1.0, 0.0, 0.0), (0.0, 1.0, 0.0)) == pytest.approx(math.pi / 2, rel=1e-15)
    u = torque_drag._tangent(0.0, 0.0)
    v = torque_drag._tangent(178.0, 0.0)
    assert math.degrees(torque_drag._angle(u, v)) == pytest.approx(178.0, rel=1e-14)


@pytest.mark.parametrize("sign", [1, -1])
def test_adaptive_quadrature_stops_at_the_integrand_rounding_floor(monkeypatch, sign):
    # Top element of [(0, 0.1, 30), (30, 0.2, 30)] at 10 m elements. With the
    # acos dogleg (0.0005817764174273226 rad, off by 1.6e-10 relative) the
    # in-plane load at the element top, Q(0) = f_top*delta + W*n0_z (load per
    # radian times the dogleg), cancels to about -1.3e-5 N (-0.02245 N/rad)
    # between terms of about 4.29 N (about 7,370 N/rad), so a purely relative 1e-13 test
    # never held and the recursion ran to 2**30 calls. The accurate dogleg
    # gives 1.429253444689 N.
    ta = (0.0015114987028135175, 0.0008726641829491543, 0.9999984769132877)
    tb = (0.0020153308079483645, 0.0011635517844751342, 0.9999972922908238)
    weight, f_top = 2456.687898089172, 7370.037502037677
    d = torque_drag._angle(ta, tb)
    n0_z = (tb[2] - math.cos(d) * ta[2]) / math.sin(d)
    q_top = f_top * d + weight * n0_z
    assert q_top == pytest.approx(-1.3062e-5, rel=1e-3)
    assert q_top / d == pytest.approx(-0.022452, rel=1e-3)
    # Independent planar form: D = 0.1 deg / 3 per element, W = 2900 N buoyed.
    dp = math.radians(0.1) / 3.0
    wp = 2900.0 * (1.0 - 1200.0 / 7850.0)
    fp = wp * (math.sin(6.0 * dp) - math.sin(3.0 * dp)) / dp
    assert fp * dp - wp * math.sin(3.0 * dp) == pytest.approx(q_top, rel=1e-3)
    # The cancelling terms are about 4.29 N each, or about 7,370 N/rad.
    assert fp * dp == pytest.approx(4.287714014, rel=1e-9)
    assert wp * math.sin(3.0 * dp) == pytest.approx(4.287727075, rel=1e-9)
    assert fp == pytest.approx(7370.037502, rel=1e-9)
    assert wp * math.sin(3.0 * dp) / dp == pytest.approx(7370.059953, rel=1e-9)
    calls = []
    original = torque_drag._adaptive

    def counted(*args, **kw):
        calls.append(1)
        assert len(calls) < 10_000
        return original(*args, **kw)

    monkeypatch.setattr(torque_drag, "_adaptive", counted)
    for delta in (0.0005817764174273226, torque_drag._angle(ta, tb)):
        calls.clear()
        value = torque_drag._rotating_normal(ta, tb, delta, sign * weight, sign * f_top, 0.0)
        assert value == pytest.approx(1.429253444689, rel=1e-8)


def test_near_vertical_azimuthal_build_returns_the_straight_element_value():
    # Reviewer case that exceeded an 18 s timeout; the element-mean
    # predecessor returned 0.000245044 kN m.
    survey = [(0, 0.1, 30), (30, 0.2, 30)]
    sections = [StringSection(30, 290.0, 0.127)]
    kw = _common(friction_open=0.30)
    out = soft_string_torque_drag(survey, sections, **kw)
    assert out["surface_torque_off_bottom_knm"] == pytest.approx(0.000245044, rel=1e-5)
