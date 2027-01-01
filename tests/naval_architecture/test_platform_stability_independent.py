"""Invented semisubmersibles, including limiting fills and interrupted GZ records."""

import math

import pytest
from scipy.optimize import brentq

from digitalmodel.naval_architecture import floating_platform_stability as fps
from digitalmodel.naval_architecture.semisub_stability import SemiInput, semisub_stability


def hull(**changes):
    data = dict(
        pontoon="twin",
        column_length_m=10,
        column_width_m=8,
        column_spacing_long_m=50,
        column_spacing_trans_m=40,
        column_top_m=25,
        pontoon_width_m=10,
        pontoon_height_m=5,
        draft_m=15,
        weight_t=9200,
        kg_m=10,
        rho_t_m3=1,
        tanks=[
            dict(name=str(y), x_m=(-10, 10), y_m=(y - 4, y + 4), z_m=(0, 5), density_t_m3=1)
            for y in (-20, 20)
        ],
    )
    return dict(data, **changes)


@pytest.mark.parametrize("form", ["twin", "ring"])
@pytest.mark.parametrize("draft", [5.01, 15, 24.99])
@pytest.mark.parametrize("water", [0, 400, 800, 1200, 1600])
def test_upright(form, draft, water):
    # Ring = enclosing block less the two end notches and the central moonpool.
    pontoon = 5 * (60 * 50 - 40 * 30 if form == "ring" else 2 * 60 * 10)
    volume = pontoon + 320 * (draft - 5)
    weight = volume - water
    kb = (2.5 * pontoon + 160 * (draft**2 - 25)) / volume
    kg = (weight * 10 + water**2 / 640) / volume
    it = 2 * 20 * (24**3 - 16**3) / 3
    il = 2 * 16 * (30**3 - 20**3) / 3
    slack = 0 < water < 1600
    ft = 2 * 20 * 8**3 / 12 / volume if slack else 0
    fl = 2 * 8 * 20**3 / 12 / volume if slack else 0
    expected = kb + it / volume - kg - ft
    r = semisub_stability(SemiInput.from_dict(hull(pontoon=form, draft_m=draft, weight_t=weight)))
    assert [r.volume_m3, r.displacement_t, r.waterplane_area_m2] == pytest.approx([volume, volume, 320])
    assert [r.kb_m, r.kg_m, r.bm_trans_m, r.bm_long_m] == pytest.approx(
        [kb, kg, it / volume, il / volume]
    )
    assert [r.free_surface_correction_m, r.free_surface_correction_long_m] == pytest.approx([ft, fl])
    assert [r.gm_trans_m, r.gm_long_m] == pytest.approx([expected, kb + il / volume - kg - fl])
    assert r.ballast.margin_with_one_unavailable_t == pytest.approx(800 - water)
    assert r.ballast.sufficient_with_one_unavailable == (water <= 800)
    gm = fps.compute_gm(volume, kg + ft, kb, 320, gamma_sw=1, waterplane_inertia_m4=it)
    assert gm == pytest.approx(expected)


def test_each_flooded_side():
    # Both voids lie below the waterline. The tilted waterplane stays inside the columns.
    spaces = [
        dict(name=str(y), x_m=(-2, 2), y_m=(y - 4, y + 4), z_m=(0, 5), permeability=0.8)
        for y in (-20, 20)
    ]
    result = semisub_stability(SemiInput.from_dict(hull(tanks=[], compartments=spaces)))
    lost = 4 * 8 * 5 * 0.8
    draft = 15 + lost / 320
    kb = ((6000 - lost) * 2.5 + 160 * (draft**2 - 25)) / 9200
    bm = 320 * (400 + 64 / 12) / 9200
    slope = brentq(lambda t: (kb - 10 + bm + bm * t * t / 2) * t - lost * 20 / 9200, 0, 0.25)
    assert 5 < draft - 24 * slope < draft + 24 * slope < 25
    for f, side in zip(result.flooded, (1, -1), strict=True):
        assert f.draft_m == pytest.approx(draft, abs=1e-6)
        assert f.flooded_volume_m3 == pytest.approx(lost)
        assert f.equilibrium_heel_deg == pytest.approx(side * math.degrees(math.atan(slope)), abs=1e-6)


def test_negative_ballast_is_infeasible_even_with_spare_tanks():
    b = semisub_stability(SemiInput.from_dict(hull(weight_t=9300))).ballast
    assert b.margin_with_one_unavailable_t == -100
    assert not b.sufficient_with_one_unavailable


def test_no_tank_cannot_hold_required_water():
    r = semisub_stability(SemiInput.from_dict(hull(weight_t=9000, tanks=[])))
    assert r.ballast.margin_with_one_unavailable_t == -200
    assert any("cannot hold" in note for note in r.notes)


@pytest.mark.parametrize("key", ["tanks", "compartments"])
def test_outside_hull(key):
    # In the open gap between twin pontoons.
    space = dict(name="gap", x_m=(-5, 5), y_m=(-5, 5), z_m=(0, 5))
    with pytest.raises(ValueError, match="gap"):
        SemiInput.from_dict(hull(**{key: [space]}))


def test_same_volume_cannot_count_as_two_tanks():
    a, b = hull()["tanks"]
    with pytest.raises(ValueError, match="overlap"):
        SemiInput.from_dict(hull(tanks=[a, b, dict(a, name="third")]))


@pytest.mark.parametrize("key", ["tank", "lcg_ft", "compartment"])
def test_unknown_hull_key(key):
    with pytest.raises(ValueError, match=key):
        SemiInput.from_dict(hull(**{key: 42}))


@pytest.mark.parametrize("gm", [0.99, 1, 2, 4, 100])
@pytest.mark.parametrize("ratio", [0, 0.1, math.sin(math.radians(16)), 0.3, 1, 1e6])
def test_semisub_criteria(gm, ratio):
    # Invented straight GZ segments, vertices at 0, 20 and 50 degrees.
    wind = fps.compute_wind_heel(ratio * gm * 9.81, 100, 10, 1000, gm)
    assert wind.heel_angle_deg == pytest.approx(math.degrees(math.asin(min(ratio, 1))))
    r = fps.check_intact_stability("semisubmersible", gm, [(0, 0), (20, 0.4), (50, 0.1)], wind)
    assert r.gz_at_30deg == pytest.approx(0.3)
    assert r.area_0_to_30 == pytest.approx(math.radians(4 + 3.5))
    assert r.area_0_to_40 == pytest.approx(math.radians(4 + 6))
    # At the 16 degree limit the supplied GZ reaches only 0.32 m.
    assert r.intact == (gm >= 1 and ratio <= math.sin(math.radians(16)) and ratio * gm <= .32)


@pytest.mark.parametrize("angles", [[0, 29], [0, 30], [0, 39], [1, 40]])
def test_insufficient_heel_coverage(angles):
    curve = [(h, h / 30) for h in angles]
    r = fps.check_intact_stability("semisubmersible", 2, curve, fps.WindHeelResult(0, 0, 0, True))
    assert r.intact is False
    if angles[-1] < 30:
        assert r.gz_at_30deg is None


@pytest.mark.parametrize("angles", [[0, 30, 20, 40], [0, 30, 30, 40]])
def test_ambiguous_angle_order(angles):
    with pytest.raises(ValueError, match="increasing"):
        fps.check_intact_stability(
            "semisubmersible", 2, [(h, h / 30) for h in angles], fps.WindHeelResult(0, 0, 0, True)
        )


def test_wind_flag_alone_cannot_override_heel_limit():
    wind = fps.WindHeelResult(17, 1, 10, True)
    r = fps.check_intact_stability("semisubmersible", 2, [(0, 0), (30, 1), (40, 1)], wind)
    assert not r.wind_criterion_ok and not r.intact


def test_gm_alone_does_not_define_kb_kg_or_bm():
    r = fps.check_intact_stability(
        "semisubmersible", 2, [(0, 0), (40, 1)], fps.WindHeelResult(0, 0, 0, True)
    )
    assert (r.kb_m, r.kz_m, r.bm_m) == (None, None, None)


def test_workflow_carries_known_hydrostatics():
    from digitalmodel.naval_architecture.workflow_calculations import run_platform_stability

    r = run_platform_stability(
        dict(
            platform_type="semisubmersible",
            vessel=dict(
                displacement_t=10250,
                kg_m=10,
                kb_m=4,
                waterplane_area_m2=320,
                waterplane_inertia_m4=120000,
            ),
            gz_curve=dict(heel_angles_deg=[0, 30, 40]),
            wind=dict(wind_pressure_kpa=0, projected_area_m2=1000, heeling_arm_m=10),
        )
    )
    assert [r["kb_m"], r["kz_m"], r["bm_m"], r["gm_m"]] == pytest.approx([4, 10, 12, 6])


def test_each_flood_case_has_a_unique_name():
    spaces = [dict(name="same", x_m=(-2, 2), y_m=(y - 4, y + 4), z_m=(0, 5)) for y in (-20, 20)]
    with pytest.raises(ValueError, match="unique"):
        SemiInput.from_dict(hull(tanks=[], compartments=spaces))


def test_descending_arm_between_samples_can_reverse_the_verdict():
    # 15 m-deg through 30, then 10*(1-4)/2 = -15 m-deg to 40.
    r = fps.check_intact_stability(
        "semisubmersible", 2, [(0, 0), (30, 1), (50, -9)], fps.WindHeelResult(0, 0, 0, True)
    )
    assert r.area_0_to_40 == pytest.approx(0)
    assert r.intact is False
