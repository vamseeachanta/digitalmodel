"""#4870: every operability verdict names its atlas configuration; a case with
another depth, tension or section escalates; the direct run screens the case's
own riser and reproduces an exact atlas node. #5351: the configuration holds the
steel strength and stiffness, and a section of another steel escalates."""
from __future__ import annotations

import time

import pytest

from digitalmodel.drilling_riser import operability_atlas as oa
from digitalmodel.drilling_riser.envelope import RiserSection
from digitalmodel.drilling_riser.operability_screening import (
    ESCALATE,
    INOPERABLE,
    OPERABLE,
    atlas_configuration,
    screen_operability,
    screen_operability_direct,
)
from digitalmodel.parametric.atlas import Atlas

_ROOT = oa.REPO_ROOT / "atlases"
_BARE = RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254)
_FOAM = RiserSection(outer_diameter_m=0.5334, wall_thickness_m=0.0254, drag_diameter_m=1.2446)

_RSU_A = {
    "water_depth_m": 1500.0, "length_m": 1500.0, "tension_n": 3.0e6,
    # 3.0 MN less 1,600 N/m over 1,500 m (operability_configs.yml, #4860)
    "bottom_tension_n": 0.6e6,
    "outer_diameter_m": 0.5334, "wall_thickness_m": 0.0254, "drag_diameter_m": 0.5334,
    # RiserSection defaults, which the atlas build uses (#5351).
    "smys_pa": 4.48e8, "youngs_modulus_pa": 2.07e11,
}


def test_every_verdict_returns_the_atlas_configuration():
    assert atlas_configuration("rsu_a__drilling") == _RSU_A
    s = screen_operability("rsu_a__drilling", 2.0, 0.5, atlas_root=_ROOT)
    assert s.in_range and s.light in (OPERABLE, INOPERABLE, ESCALATE)
    assert s.configuration == _RSU_A
    out = screen_operability("rsu_a__drilling", 99.0, 0.5, atlas_root=_ROOT)
    assert out.light == ESCALATE and out.configuration == _RSU_A
    b = screen_operability("rsu_b__hang_off", 2.0, 0.5, atlas_root=_ROOT)
    assert b.configuration["water_depth_m"] == 2000.0
    assert b.configuration["tension_n"] == 4.0e6


def test_matching_case_gives_the_same_verdict():
    plain = screen_operability("rsu_a__drilling", 2.0, 0.5, atlas_root=_ROOT)
    matched = screen_operability(
        "rsu_a__drilling", 2.0, 0.5, atlas_root=_ROOT,
        water_depth_m=1500.0, tension_n=3.0e6, section=_BARE,
    )
    assert (matched.light, matched.governing_utilisation) == (
        plain.light, plain.governing_utilisation
    )


@pytest.mark.parametrize(
    "kwargs, word",
    [
        ({"water_depth_m": 1000.0}, "water_depth_m"),
        ({"tension_n": 2.5e6}, "tension_n"),
        ({"section": _FOAM}, "drag_diameter_m"),
        ({"section": RiserSection(0.5334, 0.0222)}, "wall_thickness_m"),
        ({"section": RiserSection(0.5334, 0.0254, smys_pa=5.52e8)}, "smys_pa"),
        ({"section": RiserSection(0.5334, 0.0254, youngs_modulus_pa=1.1e11)}, "youngs_modulus_pa"),
    ],
)
def test_case_outside_the_atlas_configuration_escalates(kwargs, word):
    s = screen_operability("rsu_a__drilling", 2.0, 0.5, atlas_root=_ROOT, **kwargs)
    assert s.light == ESCALATE
    assert s.in_range is False and s.governing_utilisation is None
    assert word in s.reason and "screen_operability_direct" in s.reason
    assert s.configuration == _RSU_A


def test_section_of_weaker_steel_no_longer_gets_the_atlas_verdict():
    """#5351 example: atlas geometry, SMYS 100 MPa, rsu_a depth and tension,
    zero offset and current. The atlas node (built with SMYS 448 MPa) passes at
    about 0.25; the section's own run fails at about 1.10. Before the fix the
    screen returned the atlas verdict."""
    weak = RiserSection(0.5334, 0.0254, smys_pa=1e8)
    plain = screen_operability("rsu_a__drilling", 0.0, 0.0, atlas_root=_ROOT)
    assert plain.light == OPERABLE
    assert plain.governing_utilisation == pytest.approx(0.25, abs=0.02)
    s = screen_operability("rsu_a__drilling", 0.0, 0.0, atlas_root=_ROOT,
                           water_depth_m=1500.0, tension_n=3.0e6, bottom_tension_n=0.6e6,
                           section=weak)
    assert s.light == ESCALATE and s.governing_utilisation is None
    assert "smys_pa 1e+08 (atlas 4.48e+08)" in s.reason
    own = screen_operability_direct(section=weak, water_depth_m=1500.0, tension_n=3.0e6,
                                    bottom_tension_n=0.6e6, offset_pct=0.0,
                                    current_speed_mps=0.0, tj_stroke_m=12.0)
    assert own.governing_utilisation == pytest.approx(1.10, abs=0.02)
    assert own.configuration["smys_pa"] == 1e8


def test_atlas_material_is_the_section_default_the_build_uses():
    """The atlas build passes only OD and wall to RiserSection, so the class
    defaults are its material; the direct-run node test below confirms it."""
    default = RiserSection(0.5334, 0.0254)
    cfg = atlas_configuration("rsu_b__connected")
    assert (cfg["smys_pa"], cfg["youngs_modulus_pa"]) == (default.smys_pa, default.youngs_modulus_pa)
    assert atlas_configuration("no_such__drilling") == {}


def test_direct_run_reproduces_an_exact_atlas_node():
    """The atlas is an exact node cache, so the direct run at a node with the
    atlas configuration returns the stored node value."""
    atlas = Atlas.load(_ROOT, oa.BASENAME)
    grid = atlas.grid
    row = grid[(grid["config"] == "rsu_a__drilling") & (grid["offset_pct"] == 3.0)
               & (grid["current_speed_mps"] == 1.0)].iloc[0]
    d = screen_operability_direct(
        section=_BARE, water_depth_m=1500.0, tension_n=3.0e6, bottom_tension_n=0.6e6,
        offset_pct=3.0, current_speed_mps=1.0, tj_stroke_m=12.0,
    )
    assert d.in_range
    assert min(d.governing_utilisation, oa.UTILISATION_CEILING) == pytest.approx(
        row[oa.RESPONSE], rel=1e-12
    )
    assert d.configuration == {**_RSU_A, "tension_model": "varying"}
    assert d.provenance["atlas_id"] is None


def test_direct_run_uses_the_case_tension_and_drag():
    weight = 1600.0 * 1500.0  # apparent weight of the generic stack-up over the length
    low = screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=3.0e6,
                                    bottom_tension_n=3.0e6 - weight, offset_pct=1.0, current_speed_mps=1.0)
    high = screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=4.0e6,
                                     bottom_tension_n=4.0e6 - weight, offset_pct=1.0, current_speed_mps=1.0)
    foam = screen_operability_direct(section=_FOAM, water_depth_m=1500.0, tension_n=4.0e6,
                                     bottom_tension_n=4.0e6 - weight, offset_pct=1.0, current_speed_mps=1.0)
    assert high.governing_utilisation < low.governing_utilisation
    assert foam.governing_utilisation > high.governing_utilisation
    assert foam.configuration["drag_diameter_m"] == 1.2446


def test_direct_run_time_per_point():
    """The direct run replaces new atlas axes only while it stays near 10 ms.
    Bound at 100 ms so a slow CI machine does not fail; the measured median is
    printed with -s."""
    screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=3.0e6,
                              bottom_tension_n=0.6e6, offset_pct=2.0, current_speed_mps=0.5)
    times = []
    for _ in range(20):
        t0 = time.perf_counter()
        screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=3.0e6,
                                  bottom_tension_n=0.6e6, offset_pct=2.0, current_speed_mps=0.5)
        times.append(time.perf_counter() - t0)
    median = sorted(times)[len(times) // 2]
    print(f"direct run median {median * 1000:.1f} ms")
    assert median < 0.100


def test_direct_run_requires_a_tension_model():
    """#4860: no silent constant tension; the explicit choice is labelled."""
    with pytest.raises(ValueError, match="bottom_tension_n"):
        screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=3.0e6,
                                  offset_pct=2.0, current_speed_mps=0.5)
    constant = screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=3.0e6,
                                         constant_tension=True, offset_pct=2.0, current_speed_mps=0.5)
    varying = screen_operability_direct(section=_BARE, water_depth_m=1500.0, tension_n=3.0e6,
                                        bottom_tension_n=0.6e6, offset_pct=2.0, current_speed_mps=0.5)
    assert constant.configuration["tension_model"] == "constant"
    assert varying.governing_utilisation > constant.governing_utilisation
