"""#1281a: operating-envelope engine (offset x current x seastate).

The load-bearing checks are the anti-degeneracy guards the T2 review demanded:
the von Mises utilisation MUST rise with current (via the beam-column moment)
and the flex-joint utilisation MUST rise with offset. An envelope whose
responses don't move with its inputs is worthless.
"""

from __future__ import annotations

import os
from pathlib import Path

import numpy as np
import pytest

from digitalmodel.drilling_riser.envelope import (
    ConductorInput,
    EnvelopeCriteria,
    EnvelopeResult,
    OperatingMode,
    RigEnvelopeLimits,
    RiserSection,
    SeaState,
    compute_operating_envelope,
    resolve_envelope_criteria,
)

_CONDUCTOR = ConductorInput(
    outer_diameter_m=0.762,
    wall_thickness_m=0.0254,
    soil_modulus_n_per_m2=5.0e6,
    stand_off_m=18.0,
)


def _fixture_repo_root() -> Path:
    return Path(__file__).resolve().parent.parent / "citations" / "fixtures"


def _amjig_repo_root() -> Path:
    env = os.environ.get("LLM_WIKI_PATH")
    if not env:
        pytest.skip("LLM_WIKI_PATH required for AMJIG private-value criteria")
    root = Path(env)
    page = (
        root
        / "wikis"
        / "engineering-standards"
        / "wiki"
        / "standards"
        / "amjig-2000.md"
    )
    if not page.is_file():
        pytest.skip("amjig-2000 wiki criteria page not available")
    return root


_SECTION = RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254)
_CRITERIA = EnvelopeCriteria(
    flexjoint_angle_mean_deg=2.0,
    flexjoint_angle_max_deg=4.0,
    von_mises_design_factor=0.67,
)
_BASE = dict(
    section=_SECTION,
    water_depth_m=1500.0,
    length_m=1500.0,
    tension_n=3.0e6,
    criteria=_CRITERIA,
)


def _env(offsets, currents, seastates, **kw):
    return compute_operating_envelope(
        offsets_pct=offsets,
        current_speeds_mps=currents,
        seastates=seastates,
        **_BASE,
        **({"constant_tension": True} if "bottom_tension_n" not in kw else {}),
        **kw,
    )


# -- criteria resolution (fail-closed, fixture) --------------------------------


def test_resolve_criteria_from_fixture():
    crit = resolve_envelope_criteria(
        OperatingMode.DRILLING, repo_root=_fixture_repo_root()
    )
    assert crit.flexjoint_angle_mean_deg == 2.0
    assert crit.flexjoint_angle_max_deg == 4.0
    assert crit.von_mises_design_factor == 0.67
    assert crit.criteria_set == "16q"


def test_resolve_amjig_criteria_from_private_wiki():
    plain = resolve_envelope_criteria(
        OperatingMode.CONNECTED, criteria_set="16q", repo_root=_fixture_repo_root()
    )
    amjig = resolve_envelope_criteria(
        OperatingMode.CONNECTED,
        criteria_set="16q-amjig",
        repo_root=_amjig_repo_root(),
    )
    assert amjig.criteria_set == "16q-amjig"
    assert amjig.category
    assert (
        amjig.von_mises_design_factor != plain.von_mises_design_factor
        or amjig.flexjoint_angle_max_deg != plain.flexjoint_angle_max_deg
    )


# -- shape / typing ------------------------------------------------------------


def test_envelope_shape_and_type():
    r = _env([1.0, 2.0, 3.0], [0.5, 1.0], [SeaState(3.0, 10.0)])
    assert isinstance(r, EnvelopeResult)
    assert r.allowable_mask.shape == (3, 2, 1)
    assert r.per_limit_utilisation["flexjoint_angle"].shape == (3, 2, 1)
    assert 0.0 <= r.operable_fraction <= 1.0
    assert r.criteria_set == "16q"


def test_criteria_set_tag_propagates_to_result():
    criteria = EnvelopeCriteria(
        flexjoint_angle_mean_deg=2.0,
        flexjoint_angle_max_deg=4.0,
        von_mises_design_factor=0.67,
        criteria_set="16q-amjig",
        category="extreme",
    )
    result = compute_operating_envelope(
        **{**_BASE, "criteria": criteria},
        offsets_pct=[1.0],
        current_speeds_mps=[0.5],
        seastates=[SeaState(2.0, 9.0)], constant_tension=True
    )
    assert result.criteria_set == "16q-amjig"
    assert result.criteria_category == "extreme"


# -- ANTI-DEGENERACY GUARDS (the core T2 fix) ----------------------------------


def test_von_mises_utilisation_rises_with_current():
    r = _env([2.0], [0.25, 0.75, 1.5], [SeaState(2.0, 9.0)])
    vm = r.per_limit_utilisation["von_mises"][0, :, 0]
    assert vm[0] < vm[1] < vm[2]  # current moves the bending -> von Mises


def test_flexjoint_utilisation_rises_with_offset():
    r = _env([0.5, 1.5, 3.0], [0.5], [SeaState(2.0, 9.0)])
    fj = r.per_limit_utilisation["flexjoint_angle"][:, 0, 0]
    assert fj[0] < fj[1] < fj[2]  # offset moves the flex-joint angle


def test_seastate_moves_flexjoint_via_rao():
    # Low static offset/current so the dynamic (max-angle) check governs — the
    # regime where sea state actually drives the flex-joint utilisation.
    r = _env(
        [0.2], [0.1], [SeaState(1.0, 9.0), SeaState(6.0, 12.0)], rao_angle_deg_per_m=0.3
    )
    fj = r.per_limit_utilisation["flexjoint_angle"][0, 0, :]
    assert fj[1] > fj[0]  # bigger Hs -> bigger motion-driven max angle


# -- allowable region behaviour ------------------------------------------------


def test_benign_point_allowable_extreme_point_not():
    r = _env(
        [0.5, 8.0],  # benign vs large offset (% WD)
        [0.2, 2.5],  # mild vs strong current
        [SeaState(2.0, 9.0)],
    )
    assert bool(r.allowable_mask[0, 0, 0]) is True  # benign corner allowable
    assert bool(r.allowable_mask[1, 1, 0]) is False  # extreme corner excluded


def test_16q_and_amjig_can_produce_different_allowable_masks():
    common = dict(
        section=_SECTION,
        water_depth_m=1500.0,
        length_m=1500.0,
        tension_n=3.0e6,
        offsets_pct=np.linspace(0.5, 8.0, 8),
        current_speeds_mps=np.linspace(0.2, 2.5, 8),
        seastates=[SeaState(2.0, 9.0), SeaState(6.0, 12.0)],
        mode=OperatingMode.CONNECTED,
    )
    plain = compute_operating_envelope(
        criteria=resolve_envelope_criteria(
            OperatingMode.CONNECTED, criteria_set="16q", repo_root=_fixture_repo_root()
        ),
        **common, constant_tension=True
    )
    amjig = compute_operating_envelope(
        criteria=resolve_envelope_criteria(
            OperatingMode.CONNECTED,
            criteria_set="16q-amjig",
            repo_root=_amjig_repo_root(),
        ),
        **common, constant_tension=True
    )
    assert plain.criteria_set == "16q"
    assert amjig.criteria_set == "16q-amjig"
    assert not np.array_equal(plain.allowable_mask, amjig.allowable_mask)


def test_governing_limit_is_a_known_name():
    r = _env([4.0], [1.5], [SeaState(3.0, 10.0)])
    assert r.governing_limit[0, 0, 0] in {
        "flexjoint_angle",
        "von_mises",
        "stroke",
        "moonpool",
    }


# -- optional rig limits populate / NaN when absent ----------------------------


def test_operating_mode_selects_active_limits():
    common = dict(
        offsets_pct=[2.0],
        current_speeds_mps=[1.0],
        seastates=[SeaState(3.0, 10.0)],
        rig_limits=RigEnvelopeLimits(
            tj_stroke_m=18.0, moonpool_half_min_m=3.5, ufj_to_hull_bottom_m=20.0
        ),
    )
    drilling = compute_operating_envelope(
        **_BASE, mode=OperatingMode.DRILLING, **common, constant_tension=True
    )
    hang = compute_operating_envelope(**_BASE, mode=OperatingMode.HANG_OFF, **common, constant_tension=True)
    # drilling gates on flex-joint angle + moonpool; hang-off does not
    assert not np.isnan(drilling.per_limit_utilisation["flexjoint_angle"]).all()
    assert np.isnan(hang.per_limit_utilisation["flexjoint_angle"]).all()
    assert np.isnan(hang.per_limit_utilisation["moonpool"]).all()
    assert not np.isnan(hang.per_limit_utilisation["von_mises"]).all()


def test_stroke_and_moonpool_nan_without_rig_data():
    r = _env([2.0], [0.5], [SeaState(2.0, 9.0)])
    assert np.isnan(r.per_limit_utilisation["stroke"]).all()
    assert np.isnan(r.per_limit_utilisation["moonpool"]).all()


def test_stroke_and_moonpool_populate_with_rig_data():
    r = _env(
        [1.0, 5.0],
        [0.5],
        [SeaState(2.0, 9.0)],
        rig_limits=RigEnvelopeLimits(
            tj_stroke_m=18.0, moonpool_half_min_m=3.5, ufj_to_hull_bottom_m=20.0
        ),
        rao_heave_m_per_m=0.6,
    )
    assert not np.isnan(r.per_limit_utilisation["stroke"]).any()
    assert not np.isnan(r.per_limit_utilisation["moonpool"]).any()
    # moonpool excursion grows with offset
    mp = r.per_limit_utilisation["moonpool"][:, 0, 0]
    assert mp[1] > mp[0]


# -- #4862 moonpool clearance from the upper flex-joint angle -------------------


def _moonpool_env(offsets, *, drop=20.0, half=3.5, rao_angle=0.0, hs=0.0, **kw):
    return compute_operating_envelope(
        offsets_pct=offsets,
        current_speeds_mps=[0.5],
        seastates=[SeaState(hs, 9.0)],
        rig_limits=RigEnvelopeLimits(
            moonpool_half_min_m=half, ufj_to_hull_bottom_m=drop
        ),
        rao_angle_deg_per_m=rao_angle,
        **{**_BASE, **kw}, constant_tension=True
    )


def _upper_angle_deg(offset_pct, depth=1500.0, length=1500.0, current=0.5):
    """The upper flex-joint angle from the same static solver, called directly."""
    from digitalmodel.drilling_riser.envelope import CurrentProfile
    from digitalmodel.drilling_riser.operability import watch_circle_radius_m
    from digitalmodel.drilling_riser.riser_response import solve_static_response

    resp = solve_static_response(
        length_m=length,
        top_offset_m=watch_circle_radius_m(offset_pct, depth),
        tension_n=_BASE["tension_n"],
        ei_nm2=_SECTION.ei_nm2,
        current_load_n_per_m=CurrentProfile(current).drag_load_n_per_m(
            _SECTION.outer_diameter_m
        ), constant_tension=True
    )
    return abs(resp.angle_upper_deg)


def test_moonpool_inactive_without_ufj_drop():
    """Half-dimension alone no longer activates the limit (#4862)."""
    r = _env(
        [1.0, 5.0],
        [0.5],
        [SeaState(2.0, 9.0)],
        rig_limits=RigEnvelopeLimits(moonpool_half_min_m=12.8),
    )
    assert np.isnan(r.per_limit_utilisation["moonpool"]).all()


def test_moonpool_utilisation_is_drop_times_tan_upper_angle():
    """Hand check: UC = drop * tan(theta_upper) / (half - 0.5 m margin)."""
    import math

    drop, half = 20.0, 3.5
    r = _moonpool_env([2.0], drop=drop, half=half)
    theta = _upper_angle_deg(2.0)
    expected = drop * math.tan(math.radians(theta)) / (half - 0.5)
    assert r.per_limit_utilisation["moonpool"][0, 0, 0] == pytest.approx(
        expected, rel=1e-12
    )


def test_moonpool_not_driven_by_vessel_offset_in_deep_water():
    """1 % of 3000 m is 30 m of vessel offset, far more than a 12.8 m
    half-width; the old ratio failed every such case (30 / 12.3 = 2.44).
    The riser displacement at the hull bottom is drop * tan(theta_upper)."""
    import math

    r = _moonpool_env(
        [1.0], drop=20.0, half=12.8, water_depth_m=3000.0, length_m=3000.0
    )
    uc = r.per_limit_utilisation["moonpool"][0, 0, 0]
    theta = _upper_angle_deg(1.0, depth=3000.0, length=3000.0)
    assert uc == pytest.approx(20.0 * math.tan(math.radians(theta)) / 12.3, rel=1e-12)
    assert uc < 30.0 / 12.3


def test_moonpool_grows_with_drop_and_offset():
    a = _moonpool_env([1.0, 4.0], drop=10.0).per_limit_utilisation["moonpool"]
    b = _moonpool_env([1.0, 4.0], drop=20.0).per_limit_utilisation["moonpool"]
    assert a[1, 0, 0] > a[0, 0, 0]
    assert b[0, 0, 0] == pytest.approx(2.0 * a[0, 0, 0], rel=1e-12)


def test_moonpool_includes_rao_angle():
    """The seastate angle adds to the static upper angle, as for the max-angle check."""
    import math

    r = _moonpool_env([2.0], rao_angle=0.5, hs=2.0)
    theta = _upper_angle_deg(2.0) + 1.0
    assert r.per_limit_utilisation["moonpool"][0, 0, 0] == pytest.approx(
        20.0 * math.tan(math.radians(theta)) / 3.0, rel=1e-12
    )


def test_moonpool_zero_drop_gives_zero_and_negative_drop_raises():
    assert _moonpool_env([2.0], drop=0.0).per_limit_utilisation["moonpool"][0, 0, 0] == 0.0
    with pytest.raises(ValueError, match="ufj_to_hull_bottom_m"):
        _moonpool_env([2.0], drop=-1.0)
    with pytest.raises(ValueError, match="ufj_to_hull_bottom_m"):
        _moonpool_env([2.0], drop=float("nan"))


# -- #1346 solver-tier dynamic path (stub library) -----------------------------


def test_dynamic_amplifies_von_mises_and_carries_stub_provenance():
    common = dict(
        offsets_pct=[2.0], current_speeds_mps=[1.0], seastates=[SeaState(3.0, 12.0)]
    )
    static = compute_operating_envelope(**_BASE, **common, constant_tension=True)
    dyn = compute_operating_envelope(**_BASE, dynamic=True, **common, constant_tension=True)
    vs = static.per_limit_utilisation["von_mises"][0, 0, 0]
    vd = dyn.per_limit_utilisation["von_mises"][0, 0, 0]
    assert vd > vs  # DAF >= 1 amplifies the static von Mises
    assert vd / vs == pytest.approx(1.20, rel=1e-3)  # the stub DAF at this point
    # governance: a dynamically-amplified verdict never leaves without its marker
    assert dyn.dynamic_provenance["solver_licensed"] is False
    assert dyn.dynamic_provenance["solver_version"] == "STUB"
    assert dyn.dynamic_provenance["applies_to"] == "von_mises"
    assert "disclaimer" in dyn.dynamic_provenance


def test_dynamic_false_is_a_noop():
    common = dict(
        offsets_pct=[1.0, 3.0],
        current_speeds_mps=[0.5, 1.5],
        seastates=[SeaState(2.0, 10.0)],
    )
    a = compute_operating_envelope(**_BASE, **common, constant_tension=True)
    b = compute_operating_envelope(**_BASE, dynamic=False, **common, constant_tension=True)
    assert b.dynamic_provenance is None
    assert np.array_equal(
        a.per_limit_utilisation["von_mises"], b.per_limit_utilisation["von_mises"]
    )


def test_dynamic_out_of_coverage_escalates_von_mises():
    # offset 99% WD is outside the atlas grid -> von Mises escalates (NaN), counted
    dyn = compute_operating_envelope(
        **_BASE,
        dynamic=True,
        offsets_pct=[99.0],
        current_speeds_mps=[1.0],
        seastates=[SeaState(3.0, 12.0)], constant_tension=True
    )
    assert np.isnan(dyn.per_limit_utilisation["von_mises"][0, 0, 0])
    assert dyn.dynamic_provenance["escalated_points"] == 1


# -- #1345 wellhead/conductor moment + flex-joint hardware rating ---------------


def test_wh_moment_rises_with_offset_and_current():
    r = compute_operating_envelope(
        **_BASE,
        offsets_pct=[1.0, 4.0],
        current_speeds_mps=[0.5, 1.5],
        seastates=[SeaState(2.0, 9.0)],
        conductor=_CONDUCTOR,
        rig_limits=RigEnvelopeLimits(conductor_moment_capacity_kn_m=8000.0), constant_tension=True
    )
    whm = r.per_limit_utilisation["wh_moment"]
    assert not np.isnan(whm).any()
    assert whm[1, 0, 0] > whm[0, 0, 0]  # rises with offset (via lower-FJ shear)
    assert whm[0, 1, 0] > whm[0, 0, 0]  # rises with current


def test_wh_moment_nan_without_conductor_or_capacity():
    # no conductor input -> NaN
    a = compute_operating_envelope(
        **_BASE,
        offsets_pct=[2.0],
        current_speeds_mps=[1.0],
        seastates=[SeaState(2.0, 9.0)],
        rig_limits=RigEnvelopeLimits(conductor_moment_capacity_kn_m=8000.0), constant_tension=True
    )
    assert np.isnan(a.per_limit_utilisation["wh_moment"]).all()
    # conductor but no rated capacity (columns ship empty) -> NaN
    b = compute_operating_envelope(
        **_BASE,
        offsets_pct=[2.0],
        current_speeds_mps=[1.0],
        seastates=[SeaState(2.0, 9.0)],
        conductor=_CONDUCTOR, constant_tension=True
    )
    assert np.isnan(b.per_limit_utilisation["wh_moment"]).all()


def test_flexjoint_governing_min_uses_hardware_rating():
    common = dict(
        offsets_pct=[3.0],
        current_speeds_mps=[1.0],
        seastates=[SeaState(5.0, 11.0)],
        rao_angle_deg_per_m=0.2,
    )
    no_rating = compute_operating_envelope(**_BASE, **common, constant_tension=True)
    # a hardware rating tighter than the 4.0 deg operating max RAISES the
    # utilisation (governing min picks the smaller limit -> larger util)
    with_rating = compute_operating_envelope(
        **_BASE,
        **common,
        rig_limits=RigEnvelopeLimits(flexjoint_angle_rating_deg=1.0), constant_tension=True
    )
    assert (
        with_rating.per_limit_utilisation["flexjoint_angle"][0, 0, 0]
        > no_rating.per_limit_utilisation["flexjoint_angle"][0, 0, 0]
    )


def test_bottom_tension_raises_flexjoint_utilisation_to_the_varying_tension_angle():
    """#4860: with the lower flex-joint tension given, the envelope uses T(z)."""
    from digitalmodel.drilling_riser.envelope import CurrentProfile
    from digitalmodel.drilling_riser.operability import watch_circle_radius_m
    from digitalmodel.drilling_riser.riser_response import solve_static_response

    const = _env([1.0], [0.5], [SeaState(0.0, 1.0)])
    varying = _env([1.0], [0.5], [SeaState(0.0, 1.0)], bottom_tension_n=1.0e6)
    resp = solve_static_response(
        length_m=1500.0, top_offset_m=watch_circle_radius_m(1.0, 1500.0), tension_n=3.0e6,
        ei_nm2=_SECTION.ei_nm2, bottom_tension_n=1.0e6,
        current_load_n_per_m=CurrentProfile(0.5).drag_load_n_per_m(_SECTION.outer_diameter_m),
    )
    expected = max(abs(resp.angle_lower_deg), abs(resp.angle_upper_deg)) / 2.0
    assert varying.per_limit_utilisation["flexjoint_angle"][0, 0, 0] == pytest.approx(expected, rel=1e-9)
    assert (varying.per_limit_utilisation["flexjoint_angle"][0, 0, 0]
            > 1.5 * const.per_limit_utilisation["flexjoint_angle"][0, 0, 0])


# -- drag diameter separate from the steel section (#4873) ---------------------

_FOAM_OD_M = 1.2446  # 49 in buoyancy foam on the 21 in (0.5334 m) joint


def _envelope_at(section, offsets=(0.0,), currents=(1.0,)):
    return compute_operating_envelope(
        section=section,
        water_depth_m=1500.0,
        length_m=1500.0,
        tension_n=3.0e6,
        criteria=_CRITERIA,
        offsets_pct=list(offsets),
        current_speeds_mps=list(currents),
        seastates=[SeaState(hs_m=0.0, tp_s=1.0)], constant_tension=True
    )


def test_drag_diameter_defaults_to_steel_outer_diameter():
    assert _SECTION.drag_diameter_m is None
    assert _SECTION.hydrodynamic_diameter_m == _SECTION.outer_diameter_m
    explicit = RiserSection(0.5334, 0.0254, drag_diameter_m=0.5334)
    a = _envelope_at(_SECTION, offsets=(0.0, 3.0), currents=(0.5, 1.5))
    b = _envelope_at(explicit, offsets=(0.0, 3.0), currents=(0.5, 1.5))
    for name in a.per_limit_utilisation:
        np.testing.assert_array_equal(
            a.per_limit_utilisation[name], b.per_limit_utilisation[name]
        )


def test_drag_diameter_scales_current_angle_and_keeps_steel_stiffness():
    """At zero offset the static flex-joint angle is linear in the drag load
    w = 1/2 rho Cd D U^2, so the foam/pipe angle ratio is D_foam / D_pipe =
    1.2446 / 0.5334 = 2.3333 (hand value). Stiffness and the stress section
    stay on the steel pipe."""
    foamed = RiserSection(0.5334, 0.0254, drag_diameter_m=_FOAM_OD_M)
    assert foamed.second_moment_m4 == _SECTION.second_moment_m4
    assert foamed.ei_nm2 == _SECTION.ei_nm2
    bare_fj = _envelope_at(_SECTION).per_limit_utilisation["flexjoint_angle"][0, 0, 0]
    foam_fj = _envelope_at(foamed).per_limit_utilisation["flexjoint_angle"][0, 0, 0]
    assert foam_fj / bare_fj == pytest.approx(_FOAM_OD_M / 0.5334, rel=1e-9)
    assert foam_fj / bare_fj == pytest.approx(2.3333, abs=1e-4)


@pytest.mark.parametrize("bad", [0.0, -1.0, float("nan"), float("inf")])
def test_drag_diameter_refuses_non_positive_or_non_finite(bad):
    with pytest.raises(ValueError, match="drag_diameter_m"):
        RiserSection(0.5334, 0.0254, drag_diameter_m=bad)


def test_missing_stroke_demand():
    # At 6% offset, setdown alone is 90**2 / 3000 = 2.7 m against 2 m.
    limits = RigEnvelopeLimits(tj_stroke_m=6, tensioner_stroke_m=2)
    with pytest.raises(ValueError, match="hs_m"):
        _env([6], [0], [SeaState(np.nan, 10)], mode=OperatingMode.HANG_OFF,
             rig_limits=limits, rao_heave_m_per_m=1)
    calm = _env([6], [0], [SeaState(0, 10)], mode=OperatingMode.HANG_OFF,
                rig_limits=RigEnvelopeLimits(tensioner_stroke_m=2), rao_heave_m_per_m=1)
    assert calm.per_limit_utilisation["stroke"].item() == pytest.approx(1.35)
    assert not calm.allowable_mask.item()
