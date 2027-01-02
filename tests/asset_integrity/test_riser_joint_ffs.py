"""Drilling-riser joint FFS — envelopes, collapse depth, placement, rollup (#1292).

Physics legs are compositions of golden-tested engines; these tests pin the
composition behavior and run the synthetic riser-inspection fixtures end to end.
"""

import math
from pathlib import Path

import pandas as pd
import pytest

from digitalmodel.asset_integrity.assessment.crack_fad import assess_crack_like_flaw
from digitalmodel.asset_integrity.corroded_pipe import SMYS_PSI, modified_b31g
from digitalmodel.asset_integrity.dnv_rp_f101 import SMTS_PSI
from digitalmodel.asset_integrity.riser_joint_ffs import (
    COLLAPSE_DESIGN_FACTOR,
    DEFAULT_WELD_CVN_JOULES,
    DEPTH_CAP_BASE_METAL,
    DEPTH_CAP_WELD,
    MM_PER_IN,
    PSI_PER_MPA,
    SEAWATER_PSI_PER_FT,
    acceptable_water_depth_ft,
    collapse_pressure_psi,
    fleet_rollup,
    level1_flaw_envelope,
    place_joint,
)

DATA = Path(__file__).parent / "test_data" / "synthetic_riser_inspection"

# Nominal geometry of the inspected section.
OD, WT, GRADE, P_DESIGN = 21.25, 0.875, "X80", 500.0


# ---------------------------------------------------------------------------
# Level-1 envelope
# ---------------------------------------------------------------------------
def test_envelope_monotone_and_capped():
    env = level1_flaw_envelope(OD, WT, GRADE, P_DESIGN, region="base")
    lengths = env["max_acceptable_length_in"]
    nonzero = [v for v in lengths if v > 0]
    # deeper flaw -> shorter acceptable length
    assert nonzero == sorted(nonzero, reverse=True)
    # depths beyond the base-metal cap are excluded
    for frac, length in zip(env["depth_frac"], lengths):
        if frac > DEPTH_CAP_BASE_METAL:
            assert length == 0.0


def test_weld_region_is_fad_envelope_capped_and_monotone():
    """Weld region is the BS 7910 Option-1 fracture envelope (#1270), not the
    metal-loss engine, with the 0.60*WT practice cap applied on top."""
    p_gov = 3000.0  # high enough that physics (not the chart cap) governs
    base = level1_flaw_envelope(OD, WT, GRADE, p_gov, region="base")
    weld = level1_flaw_envelope(OD, WT, GRADE, p_gov, region="weld")
    assert weld["depth_cap_frac"] == DEPTH_CAP_WELD < DEPTH_CAP_BASE_METAL
    assert weld["method"] == "bs7910_option1_fad"
    # documented basis: Barlow hoop membrane stress, Annex J default toughness
    assert weld["weld_sigma_m_mpa"] == pytest.approx(
        p_gov * OD / (2 * WT) / PSI_PER_MPA, abs=0.01)
    assert weld["weld_cvn_joules"] == DEFAULT_WELD_CVN_JOULES
    # practice cap still excludes depths beyond 0.60*WT
    for frac, w in zip(weld["depth_frac"], weld["max_acceptable_length_in"]):
        if frac > DEPTH_CAP_WELD:
            assert w == 0.0
    # the fracture envelope genuinely differs from the metal-loss envelope
    assert any(
        w != b
        for frac, b, w in zip(base["depth_frac"],
                              base["max_acceptable_length_in"],
                              weld["max_acceptable_length_in"])
        if frac <= DEPTH_CAP_WELD)
    # deeper flaw -> shorter acceptable length
    nonzero = [v for v in weld["max_acceptable_length_in"] if v > 0]
    assert nonzero == sorted(nonzero, reverse=True)


def test_weld_campaign_end_envelope_is_stricter():
    start = level1_flaw_envelope(OD, WT, GRADE, 3000.0, region="weld")
    end = level1_flaw_envelope(
        OD, WT, GRADE, 3000.0, region="weld",
        corrosion_rate_in_per_yr=0.25 / MM_PER_IN, campaign_years=3.0,
    )
    assert all(e <= s for s, e in zip(start["max_acceptable_length_in"],
                                      end["max_acceptable_length_in"]))
    assert any(e < s for s, e in zip(start["max_acceptable_length_in"],
                                     end["max_acceptable_length_in"]))


def test_weld_tougher_metal_enlarges_envelope():
    default = level1_flaw_envelope(OD, WT, GRADE, 3000.0, region="weld")
    tough = level1_flaw_envelope(OD, WT, GRADE, 3000.0, region="weld",
                                 weld_cvn_joules=100.0)
    assert all(t >= d for d, t in zip(default["max_acceptable_length_in"],
                                      tough["max_acceptable_length_in"]))
    assert any(t > d for d, t in zip(default["max_acceptable_length_in"],
                                     tough["max_acceptable_length_in"]))


def test_weld_envelope_boundary_matches_direct_fad_check():
    """A flaw just inside the weld envelope passes the direct Option-1 FAD
    assessment; one beyond it fails — the chart is exactly crack_fad inverted."""
    env = level1_flaw_envelope(OD, WT, GRADE, 3000.0, region="weld")
    d, L = None, None
    for frac, d, L in zip(env["depth_frac"], env["depth_in"],
                          env["max_acceptable_length_in"]):
        if 0 < L < 39.0:
            break
    assert L and 0 < L < 39.0
    kwargs = dict(
        a_mm=d * MM_PER_IN, t_mm=WT * MM_PER_IN,
        sigma_m_mpa=env["weld_sigma_m_mpa"],
        sigma_y_mpa=SMYS_PSI[GRADE] / PSI_PER_MPA,
        sigma_u_mpa=SMTS_PSI[GRADE] / PSI_PER_MPA,
        cvn_joules=DEFAULT_WELD_CVN_JOULES,
    )
    on = assess_crack_like_flaw(c_mm=0.995 * L * MM_PER_IN / 2, **kwargs)
    beyond = assess_crack_like_flaw(c_mm=1.10 * L * MM_PER_IN / 2, **kwargs)
    assert on.acceptable and not beyond.acceptable


def test_campaign_end_envelope_is_stricter():
    start = level1_flaw_envelope(OD, WT, GRADE, P_DESIGN)
    end = level1_flaw_envelope(
        OD, WT, GRADE, P_DESIGN,
        corrosion_rate_in_per_yr=0.25 / 25.4, campaign_years=3.0,
    )
    assert any(e < s for s, e in zip(start["max_acceptable_length_in"],
                                     end["max_acceptable_length_in"]))
    assert all(e <= s for s, e in zip(start["max_acceptable_length_in"],
                                      end["max_acceptable_length_in"]))


def test_envelope_boundary_matches_direct_method_check():
    """A flaw on the envelope passes the direct Modified B31G check; one just
    beyond it fails — the chart is exactly the validated method inverted.
    Uses a pressure high enough that strength (not the chart's length cap)
    governs the boundary."""
    p_gov = 3000.0
    env = level1_flaw_envelope(OD, WT, GRADE, p_gov, region="base")
    frac, d, L = None, None, None
    for frac, d, L in zip(env["depth_frac"], env["depth_in"],
                          env["max_acceptable_length_in"]):
        if 0 < L < 39.0:
            break
    assert L and 0 < L < 39.0
    on = modified_b31g(OD, WT, d, L, SMYS_PSI[GRADE]).safe_pressure_psi
    beyond = modified_b31g(OD, WT, d, L * 1.10, SMYS_PSI[GRADE]).safe_pressure_psi
    assert on >= p_gov > beyond


# ---------------------------------------------------------------------------
# Collapse-limited water depth
# ---------------------------------------------------------------------------
def test_collapse_pressure_interaction_hand_value():
    r = collapse_pressure_psi(OD, WT, SMYS_PSI["X80"])
    t_over_d = WT / OD
    p_el = 2 * 30e6 * t_over_d**3 / (1 - 0.3**2)
    p_y = 2 * 80_000 * t_over_d
    assert r["p_el_psi"] == pytest.approx(p_el)
    assert r["p_y_psi"] == pytest.approx(p_y)
    assert r["p_c_psi"] == pytest.approx(p_el * p_y / math.hypot(p_el, p_y))
    assert r["p_c_psi"] < min(p_el, p_y)


def test_acceptable_depth_monotone_in_wall():
    d_nominal = acceptable_water_depth_ft(OD, WT, GRADE)
    d_corroded = acceptable_water_depth_ft(OD, 15.38 / 25.4, GRADE)
    assert d_corroded < d_nominal
    # fully-evacuated criterion qualifies the nominal wall to ~5,900 ft; a
    # mud-filled basis (lower differential head) reaches farther
    assert 5_500 < d_nominal < 6_500
    assert acceptable_water_depth_ft(
        OD, WT, GRADE, differential_head_fraction=0.5) == pytest.approx(2 * d_nominal)
    p_c = collapse_pressure_psi(OD, WT, SMYS_PSI["X80"])["p_c_psi"]
    assert d_nominal == pytest.approx(
        COLLAPSE_DESIGN_FACTOR * p_c / SEAWATER_PSI_PER_FT)


# ---------------------------------------------------------------------------
# Placement + fleet rollup on the synthetic register
# ---------------------------------------------------------------------------
def _register():
    return pd.read_csv(DATA / "gml_results_register.csv")


def test_place_severe_vs_mild_joint():
    reg = _register()
    main = reg[reg["component"] == "Line A"].groupby("joint_id")["min_life_years"].min()
    kw = dict(od_in=OD, grade=GRADE, campaign_water_depth_ft=5_000.0,
              campaign_years=3.0)
    severe = place_joint("J01", main["J01"], 15.38 / 25.4, **kw)
    mild = place_joint("J03", main["J03"], 21.0 / 25.4, **kw)
    # severe joint: life fits only mid, but its thinnest wall is not
    # collapse-qualified even at 50% campaign depth -> repair
    assert severe.eligible_zones == []
    assert severe.verdict == "REPAIR"
    assert "50% campaign depth" in severe.reason
    # mild joint (about 29 yr) qualifies everywhere including high-fatigue bands
    assert mild.verdict == "ACCEPT"
    assert mild.eligible_zones == ["bottom", "mid", "top"]


def test_degraded_joint_restricted_to_mid_string():
    p = place_joint("J-x", min_life_years=4.0, wt_min_in=WT,
                    od_in=OD, grade=GRADE,
                    campaign_water_depth_ft=5_000.0, campaign_years=3.0)
    assert p.verdict == "ACCEPT"
    assert p.eligible_zones == ["mid"]  # low-fatigue band only


def test_fleet_rollup_on_synthetic_register():
    roll = fleet_rollup(_register(), component="Line A",
                        campaign_years=3.0, n_campaigns=4)
    assert roll["n_joints"] == 26
    c = roll["campaigns"]
    assert [x["campaign"] for x in c] == [1, 2, 3, 4]
    # fitness can only shrink with horizon
    fits = [x["fit_joints"] for x in c]
    assert fits == sorted(fits, reverse=True)
    assert all(x["fit_joints"] + x["repair_joints"] == 26 for x in c)
    assert all(x["high_fatigue_qualified"] <= x["fit_joints"] for x in c)
    # campaign 1 has no repairs, but not every joint keeps the high-fatigue margin
    # (13 of 26 qualify)
    assert c[0]["high_fatigue_qualified"] < 26


def test_maximum_length_stays_on_passing_side():
    # Modified B31G hand inversion at 3000 psi, area ratio 0.85 * 0.70.
    # Intact pressure 2 * 90000 * 0.875 / 21 = 7500 psi, factor 1.39.
    env = level1_flaw_envelope(21, WT, "X80", 3000, depth_fracs=[0.70])
    (length,) = env["max_acceptable_length_in"]
    m = 0.595 / (1 - 7500 * (1 - 0.595) / (3000 * 1.39))
    z = (0.6275 - math.sqrt(0.6275**2 - 4 * 0.003375 * (m**2 - 1))) / 0.00675
    assert length == pytest.approx(math.sqrt(z * 21 * WT), abs=1e-10)
    assert modified_b31g(21, WT, 0.70 * WT, length, 80000).safe_pressure_psi >= 3000


def test_weld_pressure_product_uses_full_range():
    import numpy as np

    # Barlow hoop stress = 4000 * 20 / (2 * 1) = 40000 psi = 275.79 MPa.
    env = level1_flaw_envelope(
        np.int16(20), 1.0, "X52", np.int16(4000), region="weld",
        depth_fracs=[0.4], weld_k_mat=100, weld_sigma_b_mpa=0,
    )
    assert env["weld_sigma_m_mpa"] == 275.79
    assert env["max_acceptable_length_in"] == pytest.approx([2.5923692])


@pytest.mark.parametrize("region,frac,pressure", [("weld", 0.55, 1000), ("base", 0.80, 200)])
def test_campaign_growth_to_inclusive_cap(region, frac, pressure):
    # Growth of 0.025 in on 0.500 in wall adds 0.05 to d/t, reaching
    # 0.60 (weld) or 0.85 (DNV). The direct cap case reaches the search ceiling.
    def lengths(depth, rate):
        return level1_flaw_envelope(
            12, 0.5, "X52", pressure, region=region, method="dnv",
            depth_fracs=[depth], campaign_years=1, corrosion_rate_in_per_yr=rate,
            weld_k_mat=100, weld_sigma_b_mpa=0,
        )["max_acceptable_length_in"]

    assert lengths(frac, 0.025) == lengths(round(frac + 0.05, 2), 0) == [40]
    assert lengths(frac, 0.02500001) == [0]


def test_base_cap_includes_equality():
    # 0.85 * 0.404 = 0.3434 in, exactly at the cap. Verify the search ceiling.
    from digitalmodel.asset_integrity.ffs_acceptance_curves import _pipe_safe_pressure

    assert _pipe_safe_pressure("dnv", 12, 0.404, 0.3434, 40, "X52") > 200
    env = level1_flaw_envelope(12, 0.404, "X52", 200, method="dnv", depth_fracs=[0.85])
    assert env["max_acceptable_length_in"] == [40]


@pytest.mark.parametrize("fracs", [[], [-0.05], [False], [0], [1.2]])
def test_growth_cannot_hide_invalid_depth(fracs):
    with pytest.raises((ValueError, TypeError)):
        level1_flaw_envelope(21, WT, "X80", 3000, depth_fracs=fracs,
                             corrosion_rate_in_per_yr=0.05, campaign_years=2)


def test_weld_needs_positive_bore():
    with pytest.raises(ValueError):
        level1_flaw_envelope(2, 1, "X80", 3000, region="weld", depth_fracs=[0.2])


@pytest.mark.parametrize("args", [
    (21, True, 80000), (21, math.nan, 80000), (21, WT, -80000), (21, WT, 0),
])
def test_collapse_requires_dimensions_and_positive_strength(args):
    with pytest.raises((ValueError, TypeError)):
        collapse_pressure_psi(*args)


@pytest.mark.parametrize("grade, settings", [
    ("X80", {"design_factor": 1.5}), ("X80", {"differential_head_fraction": True}),
    ("BAD", {}),
])
def test_depth_refuses_unknown_grade_or_impossible_factors(grade, settings):
    # At unit factor: 3879.029854 psi / 0.4444 psi/ft = 8728.69 ft.
    assert acceptable_water_depth_ft(21, WT, "X80", design_factor=1) == pytest.approx(8728.69)
    with pytest.raises((ValueError, TypeError)):
        acceptable_water_depth_ft(21, WT, grade, **settings)


def test_placement_margin_cannot_waive_campaign_life():
    with pytest.raises(ValueError, match="zone_margins"):
        place_joint("J", 2, WT, od_in=21, grade="X80", campaign_water_depth_ft=4000,
                    campaign_years=3, zone_margins={"mid": 0.5})


def test_placement_does_not_wrap_life_requirement():
    import numpy as np

    # 5 * 30 = 150 years, far more than the two available.
    result = place_joint("J", 2, WT, od_in=21, grade="X80", campaign_water_depth_ft=4000,
                         campaign_years=np.int8(5), zone_margins={"mid": np.int8(30)})
    assert result.verdict == "REPAIR"


@pytest.mark.parametrize("life, years, margin", [(True, 1, 1), (2, 3, 0.5)])
def test_fleet_requires_numeric_life_and_full_horizon(life, years, margin):
    frame = pd.DataFrame(dict(component=["Line A"], joint_id=["J"], min_life_years=[life]))
    with pytest.raises(ValueError):
        fleet_rollup(frame, campaign_years=years, high_fatigue_margin=margin, n_campaigns=1)


def test_depth_rounding_cannot_overstate_the_boundary():
    env = level1_flaw_envelope(21, WT, "X80", 3000, depth_fracs=[0.653])
    (d,), (length,) = env["depth_in"], env["max_acceptable_length_in"]
    assert d == 0.653 * WT
    assert modified_b31g(21, WT, d, length, 80000).safe_pressure_psi >= 3000


def test_numpy_flag_cannot_supply_campaign_duration():
    import numpy as np

    with pytest.raises(ValueError, match="campaign_years"):
        place_joint("J", 2, WT, od_in=21, grade="X80", campaign_water_depth_ft=4000,
                    campaign_years=np.bool_(True))


def test_unused_id_category_does_not_create_a_repair():
    frame = pd.DataFrame(dict(component=["Line A"], min_life_years=[4],
                              joint_id=pd.Categorical(["J"], categories=["J", "K"])))
    result = fleet_rollup(frame, campaign_years=1, n_campaigns=1, high_fatigue_margin=1)
    assert result["n_joints"] == 1
    assert result["campaigns"][0]["repair_joints"] == 0


def test_categorical_life_text_is_counted(tmp_path):
    # Life 4 yr >= one 3 yr campaign for both joints, so two fit and none repair.
    path = tmp_path / "register.csv"
    path.write_text("component,joint_id,min_life_years\nLine A,J,4\nLine A,K,4\n")
    result = fleet_rollup(pd.read_csv(path, dtype="category"), n_campaigns=1)
    assert result["campaigns"][0]["fit_joints"] == 2
    assert result["campaigns"][0]["repair_joints"] == 0


@pytest.mark.parametrize("life", [
    pd.Categorical([True]), pd.Categorical([float("nan")]), pd.Categorical(["four"]),
])
def test_categorical_life_still_refuses_flags_and_gaps(life):
    frame = pd.DataFrame(dict(component=["Line A"], joint_id=["J"], min_life_years=life))
    with pytest.raises(ValueError):
        fleet_rollup(frame, n_campaigns=1)
